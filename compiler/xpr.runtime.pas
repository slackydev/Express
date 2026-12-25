unit xpr.Runtime;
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
  What a compiled Express program needs at run time. The program is machine code in
  the memory of the process that compiled it (xpr.machine), and calls what is here
  by address. The code that xpr.llvm writes knows it by the names that start with xr_.

  Each program has a table of what the runtime needs to know of it (TProgramTable),
  and a TProgram, which is all that it changes. There can be several at a time.

  Values
    string    as Free Pascal's AnsiString and UnicodeString
    array     as Free Pascal's: in front of the items the refcount and the last index
    object    fields. In front of them: class, refcount, size of it all (or the
              place in the list of objects that may form a cycle)
  A count below 0 is that of a constant. All memory is Free Pascal's, so a host
  shares text and arrays with the program.
}
{$I header.inc}
{$OPTIMIZATION LEVEL3}
{$R-}{$Q-}{$S-}
{$ASMMODE INTEL}
{$hints off}

interface

uses
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.Errors;

const
  TRACE_MAX = 32;

type
  // A place in the source: file (14 bits), function (18), line + 1 (20), column (12).
  // 0 is none
  TLocation = UInt64;

  // What a variable of a routine type holds is its code, as the program calls it: with
  // its arguments in registers, by their types. The runtime calls the function's thunk,
  // which takes the addresses of them all, that of the result first. 1: it raised.
  TThunk = function(Args: Pointer; Count: Int64; Refs: Pointer): Int32; cdecl;

  // ---- what the compiler makes of a program (TProgramCode) ----
  PFieldInfo = ^TFieldInfo;
  TFieldInfo = record
    Offset: Int64;
    Kind: Int32;             // of its reference (KIND_), 0 for a static array
    ClassID: Int32;
    Count, ItemSize: Int64;
    ItemFirst, ItemLast: Int32;
  end;

  PClassInfo = ^TClassInfo;
  TClassInfo = record
    ParentID: Int32;
    HasCycles: Boolean;
    Name: string;
    FieldCount: Int32;       // its own. Behind them: the parts of array items
    Fields: array of TFieldInfo;
    FreeBody: Pointer;       // its Free, as a value. nil: it has none
  end;

  // What a program refers to outside of itself: as LLVM IR declares it, and where it
  // is. nil: LLVM has it itself, or finds it in the libraries of Windows
  TLink = record
    Declaration: string;
    Address: Pointer;
    function Name(): string;
  end;
  TLinks = array of TLink;

  // A C function of the program: found the first time that it is called
  TImportInfo = record Lib, Sym: string; end;

  // What LLVM gets of a program, and what the runtime has to know of it
  TProgramCode = record
    Text: TStringArray;      // LLVM IR, in pieces
    Links: TLinks;           // all that it needs
    Files, Functions: TStringArray; // that a TLocation names
    Classes: array of TClassInfo;
    Imports: array of TImportInfo;
  end;

  PParamInfo = ^TParamInfo;
  TParamInfo = record Size, Kind: Int64; end;

  PEntryInfo = ^TEntryInfo;
  TEntryInfo = record
    Func: Pointer;
    Call: TThunk;
    Count: Int64;
    Params: PParamInfo;      // if the program starts threads
  end;

  // @xm_program: where things are in the machine code
  PProgramTable = ^TProgramTable;
  TProgramTable = record
    State: PPointer;         // where the program keeps its TProgram
    FreeBodies: PPointer;    // by class
    Entries: PEntryInfo;
    EntryCount: Int64;
    Init: procedure(); cdecl;
    Main: TThunk;
    // calls a thunk, and takes the faults that nobody handles: xr_is_fault, xr_fault
    Guard: function(Func: Pointer; Args: Pointer; Count: Int64; Refs: Pointer): Int32; cdecl;
    Ask: PInt32;             // PROGRAM_, it looks there in its loops
    CallbackErrors: PInt32;  // how many threads have one
    Globals: PByte;
    Events: PPointer;        // of TEmitOptions.Events
  end;

  // What the program's threads are asked for. It is looked at in every loop, if the
  // program was compiled so (TEmitOptions.Interruptible). raThread: one of them is to stop
  EProgramRequest = (prPause = 1, prStop = 2, prThread = 4);

  TProgram = class;

  // Of a thread, while it is inside a program. It is on the stack of who called that
  PThread = ^TThread;
  TThread = record
    Owner: TProgram;
    Outer: PThread;          // what the thread was in before
    Current: Pointer;        // the exception, with a reference
    Plain: Pointer;          // the text of an error that there is no class for yet
    CallbackError: Pointer;  // of a callback: raised when the C code returns
    Dying: Pointer;          // objects to free, linked through their refcounts
    FaultText: Pointer;      // of an exception of Free Pascal's
    Releasing: Int32;
    Halting: Int32;          // 1: Halt, 2: stopped by the host, which skips finally blocks too
    StopMe: Int32;           // StopCall asks for it
    NoPause: Int32;          // it runs a call that the host makes meanwhile
    Depth: Int32;            // of calls into the program
    Fault: Int32;            // what stopped it last: ENativeErrorKind
    OfRoutine: Int32;        // that was a call of nil
    FaultCode: UInt32;       // of Windows, for nekGeneric
    Deep: Int32;             // the stack was full: handlers may use what is kept of it
    LowGuard: Pointer;       // for those, until it is not: see StackGuard
    TraceCount: Int32;
    OnError: TRuntimeErrorEvent; // instead of the program's, for the call that it makes
    Trace: array[0..TRACE_MAX - 1] of TLocation; // where the current exception came by
  end;

  PCallback = ^TCallback;

  // One program: what is its own of the runtime
  TProgram = class(TObject)
  private
    Table: PProgramTable;
    Code: TProgramCode;
    Classes: PClassInfo;          // of Code
    Templates: array[0..Ord(High(ENativeErrorKind))] of Pointer;
    Lock: TRTLCriticalSection;    // of the cycle heap, and all that is rare
    ThreadsInside: Int32;
    ExitCode: Int32;
    // objects that may form a cycle
    Listed: PPointer;
    ListedCount, ListedSize, ListedLimit: Int64;
    // functions that C has the address of
    Shared, Unused: PCallback;
    Blocks: array of Pointer;
    // output
    OutBuffer: PByte;
    OutCount: Int32;
    OutFile: THandle;
    OutDirect: Boolean;           // a console: each line at once
    OutLock: TRTLCriticalSection;
    procedure Flush();
    procedure Put(Text: PChar; Length: Int64);
    procedure ReportToHost(Thread: PThread; const Message: string);
    procedure Report(Thread: PThread; const Message: string);
    function  CallScript(Func: TThunk; Args: Pointer; Count: Int64; Refs: Pointer): Int32; inline;
    function  EntryOf(Func: Pointer): PEntryInfo;
    function  ThunkOf(Func: Pointer): TThunk;
    procedure ListObject(Obj: Pointer);
    procedure UnlistObject(Obj: Pointer);
    function  Collect(): Int64;
    function  Invoke(Func: Pointer; Args: Pointer; Count: Int64; Refs: Pointer; Own: PPointer; AOnError: TRuntimeErrorEvent): Boolean;
    function  MakeCallback(Stub, Func: Pointer; Count: Int64; Refs: PPointer; IsShared: Boolean): Pointer;
  public
    Arguments: array of string;   // of the program, its file first. Empty: those of this process
    // An error that it did not handle has ended the program, or a call
    Unhandled: Boolean;
    // Without one, output goes to stdout, and so does the report of an error
    OnOutput: TOutputEvent;
    OnError: TRuntimeErrorEvent;

    // Its memory stays with who made it, and is needed until this is freed
    constructor Create(ATable: PProgramTable; const ACode: TProgramCode);
    destructor Destroy; override;
    // Runs the program, once. Its exit code. Its variables keep their values
    function Run(): Int32;
    // Runs a routine of it (what a variable of a method type holds). Args are the
    // addresses of the arguments, that of the result in front. Refs: of the variables
    // it was made with. False when it raised, which was told, or was stopped.
    // Own: where StopCall finds it. AOnError: instead of OnError
    function Call(Func: Pointer; const Args, Refs: array of Pointer; Own: PPointer = nil; AOnError: TRuntimeErrorEvent = nil): Boolean;
    procedure StopCall(Own: PPointer);
    procedure Ask(What: EProgramRequest; Wanted: Boolean);
    function  IsAsked(What: EProgramRequest): Boolean;
    function  Globals(): PByte;
    // Code of a TMethod for the event type of that number in TEmitOptions.Events.
    // Its Data: the address of a method's value (TExpressMethod in xpr.express)
    function  EventCode(Index: Int32): Pointer;
    // As its constructor finds it
    function  NewObject(ClassID, Size: Int64): Pointer;
    procedure Write(Text: PChar; Length: Int64; NewLine: Boolean);
    procedure WriteError(Text: PChar; Length: Int64); // to stderr, behind what is written already
  end;

  // C has the address of Code
  TCallback = record
    Owner: TProgram;
    Func: Pointer;
    Call: TThunk;            // of that
    Count: Int64;
    Refs: PPointer;
    Code: array[0..31] of Byte;
    Next: PCallback;         // of those that are shared, or not used
    State: (cbUnused, cbOwned, cbShared);
  end;

  // A method of the program, as a variable holds it
  PScriptMethod = ^TScriptMethod;
  TScriptMethod = record
    Func: Pointer;
    Count: Int64;
    Refs: Pointer;
    Owner: Pointer;
  end;

  // Raised by a native: the program ends, after its finally blocks
  EProgramHalt = class(Exception);

var
  RuntimeLinks: TLinks; // what any program may need

// ---- for the natives ----
// The thread that calls, as the program it is in sees it
function CurrentThread(): PThread;
procedure HaltProgram(Code: Int32);
procedure FreeCallback(Code: PByte);
function ReleaseObject(Obj: Pointer; Done: Boolean): Pointer;
function ClassOf(Obj: Pointer): PClassInfo;

// Counts of text and arrays. Constants keep theirs
procedure KeepValue(p: Pointer);
procedure DropArray(p: Pointer); // but not its items

// How much to ask for a block that grows a bit at a time, so that it is not copied
// each time
function WithRoom(Size: PtrUInt): PtrUInt; inline;

const
  ARRAY_HEADER = 16;

implementation

uses
  Windows, Math, xpr.Utils;

const
  KIND_STRING  = 1;
  KIND_USTRING = 2;
  KIND_ARRAY   = 3;
  KIND_CLASS   = 4;

  OBJECT_HEADER = 24;
  TEXT_HEADER   = 24;
  ANSI_TEXT     = $00010000;     // codepage: the system's; 1 byte

  // The program does not test how much is left of the stack. Windows stops it when only
  // STACK_KEPT is, which is for the handlers. That must not happen in Windows' own code,
  // or while a lock is held: what may take a while asks for STACK_ROOM more before it starts.
  STACK_KEPT = 96 shl 10;
  STACK_ROOM = 64 shl 10;
  GUARD_SIZE = 16 shl 10;

  OUT_SIZE = 1 shl 16;

type
  // What is in front of a value
  PHead = ^Int64; // what is before a value: PHead(Value)[-1] is the last of it

var
  Slot: DWORD;                  // of the thread's PThread
  SlotOffset: PtrUInt;          // of that, in what gs: has
  Multi: Boolean;               // counts are changed by several threads
  FirstThread: DWORD;           // that was in a program
  ThreadsByUs: Boolean;         // IsMultiThread is only our own doing

function TLink.Name(): string;
var Start: Int32;
begin
  Start  := Pos('@', Declaration) + 1;
  Result := Copy(Declaration, Start, Pos('(', Declaration) - Start);
end;

// ---- the stack and the thread -----------------------------------------------

// gs: is the thread's block. Its slots are at 1480, where the stack ends at 1478
function CurrentThread(): PThread; assembler; nostackframe;
asm
  mov rax, SlotOffset[rip]
  mov rax, gs:[rax]
end;

procedure SetCurrentThread(Thread: PThread); assembler; nostackframe;
asm
  mov rax, SlotOffset[rip]
  mov gs:[rax], rcx
end;

function StackHere(): PByte; assembler; nostackframe;
asm
  lea rax, [rsp + 8]
end;

function StackEnd(): PByte; assembler; nostackframe;
asm
  mov rax, gs:[$1478]
end;

procedure StackIsLow(); forward;

procedure StackCheck(); assembler; nostackframe;
asm
  mov rax, gs:[$1478]
  add rax, STACK_KEPT + STACK_ROOM
  cmp rsp, rax
  jb  @low
  ret
@low:
  jmp StackIsLow
end;

// ---- memory -----------------------------------------------------------------

function WithRoom(Size: PtrUInt): PtrUInt; inline;
begin
  Result := Size + Size shr 3 + 16;
end;

// ---- counted values ---------------------------------------------------------

function CountUp(p: Pointer): Int64; inline;
begin
  if Multi then Result := InterlockedIncrement64(PHead(p)[-2])
  else begin
    Inc(PHead(p)[-2]);
    Result := PHead(p)[-2];
  end;
end;

function CountDown(p: Pointer): Int64; inline;
begin
  if Multi then Result := InterlockedDecrement64(PHead(p)[-2])
  else begin
    Dec(PHead(p)[-2]);
    Result := PHead(p)[-2];
  end;
end;

procedure KeepValue(p: Pointer);
begin
  if (p <> nil) and (PHead(p)[-2] > 0) then CountUp(p);
end;

procedure DropText(p: Pointer); inline;
begin
  if (p <> nil) and (PHead(p)[-2] > 0) and (CountDown(p) = 0) then FreeMem(p - TEXT_HEADER);
end;

procedure DropArray(p: Pointer);
begin
  if (p <> nil) and (PHead(p)[-2] > 0) and (CountDown(p) = 0) then FreeMem(p - ARRAY_HEADER);
end;

procedure DestroyObject(Obj: Pointer); forward;

procedure xr_incref_obj(p: Pointer); cdecl;
begin
  if p <> nil then CountUp(p);
end;

procedure xr_decref_str(var Value: Pointer); cdecl;
var p: Pointer;
begin
  p := Value;
  if p = nil then Exit;
  Value := nil;
  DropText(p);
end;

procedure xr_decref_arr(var Value: Pointer); cdecl;
var p: Pointer;
begin
  p := Value;
  if p = nil then Exit;
  Value := nil;
  DropArray(p);
end;

procedure xr_decref_obj(var Value: Pointer); cdecl;
var p: Pointer;
begin
  p := Value;
  if (p = nil) or (CountDown(p) > 0) then Exit;
  Value := nil;
  DestroyObject(p);
end;

// ---- text -------------------------------------------------------------------

function TextLength(p: Pointer): Int64; inline;
begin
  if p = nil then Result := 0 else Result := PHead(p)[-1];
end;

// Of Length chars, that are not set. Not for a Length of 0
function NewText(Length: Int64): Pointer;
begin
  StackCheck();
  Result := GetMem(TEXT_HEADER + Length + 1) + TEXT_HEADER;
  PHead(Result)[-3] := ANSI_TEXT;
  PHead(Result)[-2] := 1;
  PHead(Result)[-1] := Length;
  PByte(Result + Length)^ := 0;
end;

procedure GiveText(var Value: Pointer; p: Pointer); inline; // p has a reference for it
var Old: Pointer;
begin
  Old   := Value;
  Value := p;
  DropText(Old);
end;

function TextOf(const S: string): Pointer; // a reference, for the program
begin
  Result := nil;
  AnsiString(Result) := S;
end;

procedure xr_str_set(var Value: Pointer; p: Pointer); cdecl;
begin
  KeepValue(p);
  GiveText(Value, p);
end;

procedure xr_str_char(var Value: Pointer; c: Byte); cdecl;
var p: Pointer;
begin
  p := NewText(1);
  PByte(p)^ := c;
  GiveText(Value, p);
end;

// One char of up to 16 bits, as UTF-8
procedure xr_str_uchar(var Value: Pointer; c: UInt16); cdecl;
var p: PByte;
begin
  if c < $80 then
  begin
    xr_str_char(Value, c);
    Exit;
  end;
  if c < $800 then
  begin
    p := NewText(2);
    p[0] := $C0 or (c shr 6);
    p[1] := $80 or (c and $3F);
  end else
  begin
    p := NewText(3);
    p[0] := $E0 or (c shr 12);
    p[1] := $80 or ((c shr 6) and $3F);
    p[2] := $80 or (c and $3F);
  end;
  GiveText(Value, p);
end;

procedure xr_str_cat(var Value: Pointer; a, b: Pointer); cdecl;
var
  na, nb, Size: Int64;
  p: Pointer;
  Same: Boolean;
begin
  na := TextLength(a);
  nb := TextLength(b);
  if (na = 0) or (nb = 0) then
  begin
    if na <> 0 then p := a else p := b;
    if na + nb = 0 then p := nil;
    if p = Value then Exit;
    KeepValue(p);
    GiveText(Value, p);
    Exit;
  end;
  if (a = Value) and (PHead(a)[-2] = 1) then // a := a + b, and nobody else has it
  begin
    Same := a = b;
    p    := a - TEXT_HEADER;
    Size := TEXT_HEADER + na + nb + 1;
    if MemSize(p) < PtrUInt(Size) then
    begin
      StackCheck();
      p := ReallocMem(p, WithRoom(Size));
      a := p + TEXT_HEADER;
      Value := a;
    end;
    if Same then b := a;
    Move(b^, (a + na)^, nb);
    PByte(a + na + nb)^ := 0;
    PHead(a)[-1] := na + nb;
    Exit;
  end;
  p := NewText(na + nb);
  Move(a^, p^, na);
  Move(b^, (p + na)^, nb);
  GiveText(Value, p);
end;

procedure xr_str_unique(var Value: Pointer); cdecl;
var p: Pointer;
begin
  if (Value = nil) or (PHead(Value)[-2] >= 0) then Exit;
  p := NewText(PHead(Value)[-1]);
  Move(Value^, p^, PHead(Value)[-1]);
  Value := p;
end;

procedure xr_ustr_set(var Value: UnicodeString; Utf8: Pointer); cdecl;
begin
  Value := UTF8Decode(RawByteString(Utf8));
end;

procedure xr_ustr_char(var Value: UnicodeString; c: UnicodeChar); cdecl;
begin
  Value := c;
end;

procedure xr_ustr_cat(var Value: UnicodeString; a, b: Pointer); cdecl;
begin
  Value := UnicodeString(a) + UnicodeString(b);
end;

// ---- output -----------------------------------------------------------------

procedure TProgram.Flush();
var
  Done: Int32;
  n: DWORD;
begin
  Done := 0;
  while (Done < OutCount) and WriteFile(OutFile, OutBuffer[Done], OutCount - Done, n, nil) and (n > 0) do
    Inc(Done, n);
  OutCount := 0;
end;

procedure TProgram.Put(Text: PChar; Length: Int64);
var n: Int64;
begin
  while Length > 0 do
  begin
    if OutCount = OUT_SIZE then Flush();
    n := OUT_SIZE - OutCount;
    if n > Length then n := Length;
    Move(Text^, OutBuffer[OutCount], n);
    Inc(OutCount, n);
    Inc(Text, n);
    Dec(Length, n);
  end;
end;

procedure TellHost(Event: TOutputEvent; Text: PChar; Length: Int64; NewLine: Boolean);
var s: string;
begin
  SetString(s, Text, Length);
  try
    Event(s, NewLine);
  except
  end;
end;

procedure TProgram.Write(Text: PChar; Length: Int64; NewLine: Boolean);
begin
  StackCheck();
  if Assigned(OnOutput) then
  begin
    TellHost(OnOutput, Text, Length, NewLine);
    Exit;
  end;
  EnterCriticalSection(OutLock);
  Put(Text, Length);
  if NewLine then Put(#13#10, 2);
  if OutDirect then Flush();
  LeaveCriticalSection(OutLock);
end;

procedure TProgram.WriteError(Text: PChar; Length: Int64);
var n: DWORD;
begin
  EnterCriticalSection(OutLock);
  Flush();
  if Length > 0 then WriteFile(GetStdHandle(STD_ERROR_HANDLE), Text^, Length, n, nil);
  LeaveCriticalSection(OutLock);
end;

procedure xr_print(p: Pointer); cdecl;
begin
  CurrentThread()^.Owner.Write(p, TextLength(p), True);
end;

// ---- errors -----------------------------------------------------------------

procedure AddTrace(Thread: PThread; Location: TLocation);
begin
  if Thread^.TraceCount < TRACE_MAX then Thread^.Trace[Thread^.TraceCount] := Location;
  Inc(Thread^.TraceCount);
end;

// Its reference. Message, the first field, goes with it
procedure ReleaseException(Obj: Pointer); inline;
begin
  if Obj <> nil then xr_decref_obj(Obj);
end;

procedure SetException(Thread: PThread; Obj: Pointer); inline;
var Old: Pointer;
begin
  Old := Thread^.Current;
  Thread^.Current := Obj;
  ReleaseException(Old);
end;

// Message: a text that this gets the reference of
procedure RaiseText(Kind: Int32; Message: Pointer; Location: TLocation);
var
  Thread: PThread;
  Template, p: Pointer;
  Size: Int64;
begin
  Thread   := CurrentThread();
  Template := Thread^.Owner.Templates[Kind];
  if Template = nil then Template := Thread^.Owner.Templates[Ord(nekGeneric)];
  Thread^.TraceCount := 0;
  if Location <> 0 then AddTrace(Thread, Location);
  if Template = nil then // the program has not come to the classes of exceptions yet
  begin
    DropText(Thread^.Plain);
    if Message = nil then Message := TextOf('error');
    Thread^.Plain := Message;
    SetException(Thread, nil);
    Exit;
  end;
  Size := PHead(Template)[-1];
  p    := AllocMem(Size) + OBJECT_HEADER;
  PHead(p)[-3] := PHead(Template)[-3];
  PHead(p)[-2] := 1;
  PHead(p)[-1] := Size;
  PPointer(p)^  := Message;
  SetException(Thread, p);
end;

procedure xr_raise_div(Location: TLocation); cdecl;
begin
  RaiseText(Ord(nekDivByZero), TextOf('Division by zero'), Location);
end;

// By the script, which gives its reference away
procedure xr_raise(Obj: Pointer; Location: TLocation); cdecl;
var Thread: PThread;
begin
  Thread := CurrentThread();
  if Thread^.Halting <> 0 then Exit;
  if Obj = nil then
  begin
    RaiseText(Ord(nekAccessViolation), TextOf('Access violation'), Location);
    Exit;
  end;
  if Obj = Thread^.Current then Exit; // the one it handles, once more
  Thread^.TraceCount := 0;
  AddTrace(Thread, Location);
  SetException(Thread, Obj);
end;

procedure xr_raise_range(Value: Pointer; Index: Int64; IsText: Int32; Template: Pointer; Location: TLocation); cdecl;
var
  Text: string;
  Kept: Pointer;
  Owner: TProgram;
begin
  if Value = nil then Text := 'Out of range, array is empty!'
  else Text := 'Out of range: Index=' + IntToStr(Index) + ' for Array[0..' + IntToStr(PHead(Value)[-1] - IsText) + ']';
  Owner := CurrentThread()^.Owner;
  Kept  := Owner.Templates[Ord(nekRange)];
  Owner.Templates[Ord(nekRange)] := Template;
  RaiseText(Ord(nekRange), TextOf(Text), Location);
  Owner.Templates[Ord(nekRange)] := Kept;
end;

procedure xr_at(Location: TLocation); cdecl;
begin
  AddTrace(CurrentThread(), Location);
end;

function xr_is_halting(): Int32; cdecl;
begin
  Result := CurrentThread()^.Halting;
end;

function xr_is_stopped(): Int32; cdecl;
begin
  Result := Ord(CurrentThread()^.Halting = 2);
end;

procedure HaltProgram(Code: Int32);
begin
  CurrentThread()^.Owner.ExitCode := Code;
  raise EProgramHalt.Create('Halt');
end;

procedure StackGuard(Thread: PThread); forward;

procedure xr_get_exception(var Value: Pointer); cdecl;
var
  Thread: PThread;
  Old: Pointer;
begin
  Thread := CurrentThread();
  if Thread^.Deep <> 0 then StackGuard(Thread);
  Old := Value;
  if Old = Thread^.Current then Exit;
  xr_incref_obj(Thread^.Current);
  Value := Thread^.Current;
  ReleaseException(Old);
end;

procedure xr_unset_exception(); cdecl;
begin
  SetException(CurrentThread(), nil);
end;

// Of the exceptions that the runtime raises, one of each kind. It has a reference:
// a host may call the program when it has ended
procedure xr_set_template(Kind: Int32; Obj: Pointer); cdecl;
var Owner: TProgram;
begin
  Owner := CurrentThread()^.Owner;
  if (Kind < 0) or (Kind > High(Owner.Templates)) then Exit;
  xr_incref_obj(Obj);
  ReleaseException(Owner.Templates[Kind]);
  Owner.Templates[Kind] := Obj;
end;

// ---- an error that nobody handled -------------------------------------------

function LineOf(Location: TLocation): Int32;
begin
  Result := Int32((Location shr 12) and $FFFFF) - 1;
end;

function TraceText(Thread: PThread): string;
var
  i: Int32;
  Location: TLocation;
  Name: string;
begin
  Result := '';
  for i := 0 to Thread^.TraceCount - 1 do
  begin
    if i = TRACE_MAX then
      Exit(Result + '  ... and ' + IntToStr(Thread^.TraceCount - TRACE_MAX) + ' more calls' + LineEnding);
    Location := Thread^.Trace[i];
    Name     := Thread^.Owner.Code.Functions[(Location shr 32) and $3FFFF];
    if i = 0 then Result += 'from ' else Result += '  at ';
    if Name <> '' then Result += Name + ' ';
    Result += '(' + Thread^.Owner.Code.Files[Location shr 50] + ':' + IntToStr(LineOf(Location)) + ':' +
              IntToStr(Location and $FFF) + ')' + LineEnding;
  end;
end;

procedure TProgram.ReportToHost(Thread: PThread; const Message: string);
var
  Where: TDocPos;
  Event: TRuntimeErrorEvent;
begin
  Event := Thread^.OnError;
  if not Assigned(Event) then Event := OnError;
  Where := NoDocPos;
  if Thread^.TraceCount > 0 then
  begin
    Where.Document := Code.Files[Thread^.Trace[0] shr 50];
    Where.Line     := LineOf(Thread^.Trace[0]);
    Where.Column   := Int32(Thread^.Trace[0] and $FFF) - 1; // it is kept from 0
  end;
  try
    Event(Message, Where, TraceText(Thread));
  except
  end;
end;

procedure TProgram.Report(Thread: PThread; const Message: string);
var Text: string;
begin
  Text := '=== Fatal RuntimeError ====================' + LineEnding + Message + LineEnding + TraceText(Thread);
  EnterCriticalSection(OutLock);
  Write(PChar(Text), Length(Text), False);
  Flush();
  LeaveCriticalSection(OutLock);
end;

procedure xr_unhandled(); cdecl;
var
  Thread: PThread;
  Owner: TProgram;
  Message: Pointer;
begin
  Thread := CurrentThread();
  Owner  := Thread^.Owner;
  if (Thread^.Halting <> 0) or ((Thread^.Current = nil) and (Thread^.Plain = nil)) then Exit;
  if Thread^.Current <> nil then Message := PPointer(Thread^.Current)^ else Message := Thread^.Plain;
  if Owner.ExitCode = 0 then Owner.ExitCode := 1;
  Owner.Unhandled := True;
  if Assigned(Thread^.OnError) or Assigned(Owner.OnError) then Owner.ReportToHost(Thread, string(Message))
  else                                                   Owner.Report(Thread, string(Message));
  SetException(Thread, nil);
  DropText(Thread^.Plain);
  Thread^.Plain := nil;
end;

// ---- faults -----------------------------------------------------------------

{ The program tests no pointer: the processor finds a bad one, and Windows looks for
  who handles that, up the stack. Those are the functions of the program that have a
  handler (xpr.llvm), and Guard. An exception of Free Pascal's gets there too. }

const
  ACCESS_VIOLATION = $C0000005;
  STACK_OVERFLOW   = $C00000FD;
  PASCAL_EXCEPTION = $E0465043; // its object, and the frames it came from, are in Info
  OWN_FAULT        = $E0587072; // of Fault()

type
  PPRecord = ^PRecord;
  PRecord = ^TRecord;
  TRecord = record
    Code, Flags: UInt32;
    Next, Address: Pointer;
    Count: UInt32;
    Info: array[0..14] of UInt64;
  end;

function __current_exception(): PPRecord; cdecl; external 'ucrtbase.dll'; // in a handler
function SetThreadStackGuarantee(var Size: ULONG): LongBool; stdcall; external 'kernel32.dll';

// As if the processor had found it
procedure Fault(Kind: ENativeErrorKind);
var Info: UInt64;
begin
  Info := Ord(Kind);
  RaiseException(OWN_FAULT, 1, 1, @Info);
end;

procedure xr_abstract(); cdecl;
begin
  Fault(nekAbstract);
end;

procedure StackIsLow();
var Thread: PThread;
begin
  Thread := CurrentThread();
  if (Thread^.Deep <> 0) and (StackHere() > StackEnd() + STACK_KEPT div 3) then Exit;
  Thread^.Deep := 1;
  Fault(nekStackOverflow);
end;

// Windows tells once that the stack is full: the page that it watches is used then.
// Another is set, as soon as the handlers are back where there is room.
procedure StackGuard(Thread: PThread);
var
  Here, Last, Place: PByte;
  Old: DWORD;
begin
  // a guard that stays behind would stop Windows when it looks for the next handler
  if Thread^.LowGuard <> nil then VirtualProtect(Thread^.LowGuard, GUARD_SIZE, PAGE_READWRITE, @Old);
  Thread^.LowGuard := nil;

  Here  := StackHere();
  Last  := StackEnd();
  Place := Last + STACK_KEPT;
  if Here < Place + STACK_ROOM + 8192 then Place := Here - STACK_KEPT div 3
  else                                     Thread^.Deep := 0;
  if Place < Last + GUARD_SIZE then Exit;
  Place := Pointer(PtrUInt(Place) and not PtrUInt(4095));
  if Thread^.Deep <> 0 then Thread^.LowGuard := Place;
  VirtualProtect(Place, GUARD_SIZE, PAGE_READWRITE or PAGE_GUARD, @Old);
end;

function KindOf(E: TObject): ENativeErrorKind;
begin
  if      E is EDivByZero       then Result := nekDivByZero
  else if E is EAccessViolation then Result := nekAccessViolation
  else if E is EInvalidCast     then Result := nekInvalidCast
  else if E is EIntOverflow     then Result := nekIntOverflow
  else if E is EStackOverflow   then Result := nekStackOverflow
  else if E is EOutOfMemory     then Result := nekOutOfMemory
  else if E is EConvertError    then Result := nekConvert
  else if E is EAbstractError   then Result := nekAbstract
  else if E is ERangeError      then Result := nekRange
  else                               Result := nekGeneric;
end;

procedure TakeFault(const R: TRecord);
var
  Thread: PThread;
  E: TObject;
begin
  Thread := CurrentThread();
  Thread^.OfRoutine := 0;
  Thread^.FaultCode := R.Code;
  case R.Code of
    ACCESS_VIOLATION:
      begin
        Thread^.Fault := Ord(nekAccessViolation);
        // it went to nil, or took the class of nil for a method
        Thread^.OfRoutine := Ord((R.Info[0] = 8) or (Int64(R.Info[1]) = -24));
      end;
    STACK_OVERFLOW:
      begin
        Thread^.Fault := Ord(nekStackOverflow);
        Thread^.Deep  := 1;
      end;
    OWN_FAULT: Thread^.Fault := R.Info[0];
    PASCAL_EXCEPTION:
      begin
        E := TObject(PtrUInt(R.Info[1]));
        Thread^.Fault := Ord(KindOf(E));
        DropText(Thread^.FaultText);
        Thread^.FaultText := nil;
        if E is Exception then
        begin
          Thread^.FaultText := TextOf(Exception(E).Message);
          if E is EHeapMemoryError then Exception(E).FreeInstance() // the same object each time
          else                          E.Free();
        end;
        if R.Info[2] > 0 then FreeMem(Pointer(PtrUInt(R.Info[3])));
      end;
  else
    Thread^.Fault := Ord(nekGeneric);
  end;
end;

// The program's handlers, before the stack is unwound to them. They take all
procedure xr_caught(); cdecl;
begin
  TakeFault(__current_exception()^^);
end;

// Of Guard: is it for that? Not what is no error, such as the name of a thread
function xr_is_fault(Info: PPRecord): Int32; cdecl;
begin
  Result := Ord(Info^^.Code shr 30 = 3);
  if Result <> 0 then TakeFault(Info^^);
end;

procedure LetGo(var Section: TRTLCriticalSection);
begin
  while Section.OwningThread = GetCurrentThreadId() do LeaveCriticalSection(Section);
end;

// The handler starts: makes an exception of it
procedure xr_fault(Location: TLocation); cdecl;
var
  Thread: PThread;
  Text: string;
begin
  Thread := CurrentThread();
  // a bad pointer that it gave to the runtime
  LetGo(Thread^.Owner.Lock);
  LetGo(Thread^.Owner.OutLock);
  if Thread^.Deep <> 0 then StackGuard(Thread);
  if Thread^.FaultText <> nil then
  begin
    RaiseText(Thread^.Fault, Thread^.FaultText, Location);
    Thread^.FaultText := nil;
    Exit;
  end;
  if      Thread^.Fault = Ord(nekStackOverflow) then Text := 'Stack overflow'
  else if Thread^.Fault = Ord(nekAbstract)      then Text := 'Abstract method called or invalid VMT'
  else if Thread^.Fault = Ord(nekGeneric)       then Text := 'External exception ' + IntToHex(Thread^.FaultCode, 8)
  else if Thread^.OfRoutine <> 0                then Text := 'Access violation: call of a nil routine'
  else                                               Text := 'Access violation';
  RaiseText(Thread^.Fault, TextOf(Text), Location);
end;

// ---- objects ----------------------------------------------------------------

function ClassOf(Obj: Pointer): PClassInfo;
begin
  Result := CurrentThread()^.Owner.Classes + PHead(Obj)[-3];
end;

function xr_new(ClassID, Size: Int64): Pointer; cdecl;
begin
  StackCheck();
  Result := GetMem(Size);
  FillChar(Result^, Size, 0);
  Inc(Result, OBJECT_HEADER);
  PHead(Result)[-3] := ClassID;
  PHead(Result)[-2] := 1;
  PHead(Result)[-1] := Size;
end;

// Of a class that can form a cycle
function xr_new_listed(ClassID, Size: Int64): Pointer; cdecl;
begin
  Result := xr_new(ClassID, Size);
  CurrentThread()^.Owner.ListObject(Result);
end;

procedure xr_release(var Value: Pointer); cdecl;
var p: Pointer;
begin
  p := Value;
  Value := nil;
  if p <> nil then FreeMem(p - OBJECT_HEADER);
end;

function IsA(Classes: PClassInfo; ID, Wanted: Int64): Boolean;
begin
  while ID >= 0 do
  begin
    if ID = Wanted then Exit(True);
    ID := Classes[ID].ParentID;
  end;
  Result := False;
end;

function xr_is(Obj: Pointer; ClassID: Int32): Boolean; cdecl;
begin
  Result := (Obj <> nil) and IsA(CurrentThread()^.Owner.Classes, PHead(Obj)[-3], ClassID);
end;

procedure RaiseCast(Classes: PClassInfo; From, Wanted: Int64; Location: TLocation);
begin
  RaiseText(Ord(nekInvalidCast), TextOf('Invalid class cast: cannot cast an object of class ' +
            Classes[From].Name + ' to ' + Classes[Wanted].Name), Location);
end;

function xr_cast(var Value: Pointer; Obj: Pointer; ClassID: Int32; Location: TLocation): Int32; cdecl;
var Classes: PClassInfo;
begin
  Result := 0;
  if Obj <> nil then
  begin
    Classes := CurrentThread()^.Owner.Classes;
    if not IsA(Classes, PHead(Obj)[-3], ClassID) then
    begin
      RaiseCast(Classes, PHead(Obj)[-3], ClassID, Location);
      Exit(1);
    end;
    CountUp(Obj);
  end;
  Value := Obj;
end;

procedure ReleaseFields(Base: PByte; Fields: PFieldInfo; First, Last: Int32);
var
  k: Int32;
  n: Int64;
  f: PFieldInfo;
  Place: PPointer;
  p: Pointer;
begin
  for k := First to Last do
  begin
    f := Fields + k;
    if f^.Kind = 0 then // a static array
    begin
      for n := 0 to f^.Count - 1 do
        ReleaseFields(Base + f^.Offset + n * f^.ItemSize, Fields, f^.ItemFirst, f^.ItemLast);
      Continue;
    end;
    Place := PPointer(Base + f^.Offset);
    p     := Place^;
    if p = nil then Continue;
    Place^ := nil;
    case f^.Kind of
      KIND_CLASS:
        if CountDown(p) <= 0 then DestroyObject(p);
      KIND_ARRAY:
        if (PHead(p)[-2] > 0) and (CountDown(p) = 0) then
        begin
          if f^.ItemLast >= f^.ItemFirst then
            for n := 0 to PHead(p)[-1] do
              ReleaseFields(p + n * f^.ItemSize, Fields, f^.ItemFirst, f^.ItemLast);
          FreeMem(p - ARRAY_HEADER);
        end;
    else
      DropText(p);
    end;
  end;
end;

procedure FinalizeObject(Owner: TProgram; Obj: Pointer);
var c: PClassInfo;
begin
  c := Owner.Classes + PHead(Obj)[-3];
  if c^.HasCycles then Owner.UnlistObject(Obj);
  if c^.FieldCount > 0 then ReleaseFields(Obj, PFieldInfo(c^.Fields), 0, c^.FieldCount - 1);
end;

// The + 1 keeps its count from being 0, which a cycle collection would take for garbage
procedure QueueDying(Thread: PThread; Obj: Pointer); inline;
begin
  PHead(Obj)[-2] := PtrInt(Thread^.Dying) + 1;
  Thread^.Dying   := Obj;
end;

function NextDying(Thread: PThread): Pointer; inline;
begin
  Result := Thread^.Dying;
  Thread^.Dying := Pointer(PHead(Result)[-2] - 1);
end;

// Frees an object whose last reference is gone, then those it alone kept. One after
// the other: a long list would overflow the stack if nested. Its Free is not called.
procedure DestroyObject(Obj: Pointer);
var
  Thread: PThread;
  Last: Pointer;
begin
  Thread := CurrentThread();
  if Thread^.Releasing <> 0 then // that handles it
  begin
    QueueDying(Thread, Obj);
    Exit;
  end;
  Last := Thread^.Dying;
  Thread^.Releasing := 1;
  while True do
  begin
    FinalizeObject(Thread^.Owner, Obj);
    FreeMem(Obj - OBJECT_HEADER);
    if Thread^.Dying = Last then Break;
    Obj := NextDying(Thread);
  end;
  Thread^.Releasing := 0;
end;

// The same for __object_free (system/internals.xpr): stops at an object whose class
// has a Free, and gives it with a count of 1. That is called, then this with Done set.
function ReleaseObject(Obj: Pointer; Done: Boolean): Pointer;
var
  Thread: PThread;
  Owner: TProgram;
begin
  Thread := CurrentThread();
  Owner  := Thread^.Owner;
  Result := nil;
  if Done then
  begin
    if CountDown(Obj) > 0 then Obj := nil; // its Free stored it somewhere: it lives on
  end else if Owner.Classes[PHead(Obj)[-3]].FreeBody <> nil then
    Exit(Obj);

  Thread^.Releasing := 1;
  while True do
  begin
    if Obj <> nil then
    begin
      FinalizeObject(Owner, Obj);
      FreeMem(Obj - OBJECT_HEADER);
    end;
    if Thread^.Dying = nil then Break;
    Obj := NextDying(Thread);
    if Owner.Classes[PHead(Obj)[-3]].FreeBody <> nil then
    begin
      PHead(Obj)[-2] := 1;
      Result := Obj;
      Break;
    end;
  end;
  Thread^.Releasing := 0;
end;

// ---- objects that keep only each other alive --------------------------------

{ Only objects of a class that can form a cycle are listed. A collection counts, for
  each, the references that come from other listed objects. One with more references
  than that is held from outside: it stays, with all it reaches. The rest is freed.
  Nothing is collected while another thread is inside the program. }

const
  MIN_LIMIT = 4096;

type
  EVisit = (viCount, viRestore, viKeep);

  TWalk = record
    Listed: PPointer;
    ListedCount: Int64;
    Outside: PInt64;     // of each: references from elsewhere
    Work: PPointer;
    Top: Int64;
  end;

procedure TProgram.ListObject(Obj: Pointer);
begin
  EnterCriticalSection(Lock);
  if ListedCount >= ListedLimit then Collect();
  if ListedCount = ListedSize then
  begin
    ListedSize := 2 * ListedSize + 64;
    ReallocMem(Listed, ListedSize * SizeOf(Pointer));
  end;
  Listed[ListedCount] := Obj;
  PHead(Obj)[-1]     := ListedCount;
  Inc(ListedCount);
  LeaveCriticalSection(Lock);
end;

procedure TProgram.UnlistObject(Obj: Pointer);
var
  n: Int64;
  Last: Pointer;
begin
  EnterCriticalSection(Lock);
  n := PHead(Obj)[-1];
  Dec(ListedCount);
  Last := Listed[ListedCount];
  Listed[n]        := Last;
  PHead(Last)[-1] := n;
  if (ListedLimit > MIN_LIMIT) and (ListedCount < ListedLimit div 4) then ListedLimit := ListedLimit div 2;
  LeaveCriticalSection(Lock);
end;

// An array may have several owners: viCount counts its references down too, and
// looks at the items when none are left, so all came from here
procedure Visit(var w: TWalk; Base: PByte; Fields: PFieldInfo; First, Last: Int32; What: EVisit);
var
  k: Int32;
  n: Int64;
  f: PFieldInfo;
  p: Pointer;
  Inside: Boolean;
begin
  for k := First to Last do
  begin
    f := Fields + k;
    if f^.Kind = 0 then
    begin
      for n := 0 to f^.Count - 1 do
        Visit(w, Base + f^.Offset + n * f^.ItemSize, Fields, f^.ItemFirst, f^.ItemLast, What);
      Continue;
    end;
    p := PPointer(Base + f^.Offset)^;
    if p = nil then Continue;
    if f^.Kind = KIND_ARRAY then
    begin
      if (f^.ItemLast < f^.ItemFirst) or (PHead(p)[-2] < 0) then Continue;
      Inside := (What = viKeep) or (PHead(p)[-2] = Ord(What = viCount));
      if What = viCount   then Dec(PHead(p)[-2]);
      if What = viRestore then Inc(PHead(p)[-2]);
      if Inside then
        for n := 0 to PHead(p)[-1] do
          Visit(w, p + n * f^.ItemSize, Fields, f^.ItemFirst, f^.ItemLast, What);
    end else if (f^.Kind = KIND_CLASS) and (What <> viRestore) then
    begin
      n := PHead(p)[-1]; // or a size, for an object that is not listed
      if (n < 0) or (n >= w.ListedCount) or (w.Listed[n] <> p) then Continue;
      if What = viCount then Dec(w.Outside[n])
      else if w.Outside[n] = 0 then
      begin
        w.Outside[n]  := 1;
        w.Work[w.Top] := p;
        Inc(w.Top);
      end;
    end;
  end;
end;

// How many objects it freed
function TProgram.Collect(): Int64;
var
  w: TWalk;
  i: Int64;
  Inside: Int32;

  procedure VisitObject(Obj: Pointer; What: EVisit);
  var c: PClassInfo;
  begin
    c := Classes + PHead(Obj)[-3];
    Visit(w, Obj, PFieldInfo(c^.Fields), 0, c^.FieldCount - 1, What);
  end;

begin
  Result := 0;
  EnterCriticalSection(Lock);
  Inside := Ord((CurrentThread() <> nil) and (CurrentThread()^.Owner = Self));
  if (ListedCount = 0) or (ThreadsInside > Inside) then
  begin
    LeaveCriticalSection(Lock);
    Exit;
  end;
  w.Listed      := Listed;
  w.ListedCount := ListedCount;
  w.Outside     := GetMem(ListedCount * SizeOf(Int64));
  w.Work        := GetMem(ListedCount * SizeOf(Pointer));
  w.Top         := 0;
  for i := 0 to ListedCount - 1 do w.Outside[i] := PHead(Listed[i])[-2];
  for i := 0 to ListedCount - 1 do VisitObject(Listed[i], viCount);
  for i := 0 to ListedCount - 1 do VisitObject(Listed[i], viRestore);
  for i := 0 to ListedCount - 1 do
    if w.Outside[i] <> 0 then
    begin
      w.Work[w.Top] := Listed[i];
      Inc(w.Top);
    end;
  while w.Top > 0 do
  begin
    Dec(w.Top);
    VisitObject(w.Work[w.Top], viKeep);
  end;

  // a reference more on each keeps them all in place while their fields go
  for i := 0 to ListedCount - 1 do
    if w.Outside[i] = 0 then
    begin
      Inc(PHead(Listed[i])[-2]);
      w.Work[Result] := Listed[i];
      Inc(Result);
    end;
  for i := 0 to Result - 1 do FinalizeObject(Self, w.Work[i]);
  for i := 0 to Result - 1 do FreeMem(w.Work[i] - OBJECT_HEADER);
  FreeMem(w.Outside);
  FreeMem(w.Work);
  ListedLimit := 2 * ListedCount;
  if ListedLimit < MIN_LIMIT then ListedLimit := MIN_LIMIT;
  LeaveCriticalSection(Lock);
end;

// ---- threads that come and go -----------------------------------------------

type
  // What a thread was in before it came to the program
  TVisit = record
    Outer: PThread;
    Thread: PThread;
    Current: Pointer;
    Halting: Int32;
    Floats: UInt32;
    Own: TThread;       // for the first time that it is in this program
  end;

procedure EnterProgram(Owner: TProgram; var v: TVisit);
var
  Thread: PThread;
  Size: ULONG;
begin
  // floating point as the program expects it: no division raises
  v.Floats := GetMXCSR();
  SetMXCSR($1F80);
  v.Outer := CurrentThread();
  Thread  := v.Outer;
  while (Thread <> nil) and (Thread^.Owner <> Owner) do Thread := Thread^.Outer;
  if Thread = nil then
  begin
    Thread := @v.Own;
    FillChar(Thread^, PtrUInt(@PThread(nil)^.Trace), 0);
    Thread^.Owner := Owner;
    Thread^.Outer := v.Outer;
    if v.Outer = nil then
    begin
      Size := STACK_KEPT;
      SetThreadStackGuarantee(Size);
      if FirstThread = 0 then FirstThread := GetCurrentThreadId();
      if (FirstThread <> GetCurrentThreadId()) or (IsMultiThread and not ThreadsByUs) then Multi := True;
    end;
    EnterCriticalSection(Owner.Lock); // a collection is not to be going on
    Inc(Owner.ThreadsInside);
    LeaveCriticalSection(Owner.Lock);
  end;
  Inc(Thread^.Depth);
  v.Thread  := Thread;
  v.Current := Thread^.Current; // that it handles now, if any
  v.Halting := Thread^.Halting;
  Thread^.Current := nil;
  SetCurrentThread(Thread);
end;

procedure LeaveProgram(var v: TVisit);
var Thread: PThread;
begin
  Thread := v.Thread;
  SetException(Thread, v.Current);
  Thread^.Halting := v.Halting;
  Dec(Thread^.Depth);
  if Thread^.Depth = 0 then
  begin
    DropText(Thread^.Plain);
    DropText(Thread^.FaultText);
    ReleaseException(Thread^.CallbackError);
    InterlockedDecrement(Thread^.Owner.ThreadsInside);
  end;
  SetCurrentThread(v.Outer);
  SetMXCSR(v.Floats);
end;

function TProgram.CallScript(Func: TThunk; Args: Pointer; Count: Int64; Refs: Pointer): Int32; inline;
begin
  Result := Table^.Guard(Pointer(Func), Args, Count, Refs);
end;

function TProgram.EntryOf(Func: Pointer): PEntryInfo;
var i: Int64;
begin
  for i := 0 to Table^.EntryCount - 1 do
    if Table^.Entries[i].Func = Func then Exit(Table^.Entries + i);
  Result := nil;
end;

function TProgram.ThunkOf(Func: Pointer): TThunk;
var e: PEntryInfo;
begin
  e := EntryOf(Func);
  if e = nil then Result := nil else Result := e^.Call;
end;

// ---- threads that the program starts ----------------------------------------

type
  PStart = ^TStart;
  TStart = record
    Owner: TProgram;
    Info: PEntryInfo;   // nil when it was started with nil
    Count, RefCount: Int64;
    Args: PPointer;     // the RefCount others are behind those
    Values: PByte;
  end;

// Of a value that a thread gets a copy of. -1: it gets the variable itself
function ParamSize(s: PStart; Index: Int64; out Kind: Int64): Int64;
begin
  Kind   := 0;
  Result := -1;
  if (s^.Info = nil) or (Index >= s^.Info^.Count) then Exit;
  Result := s^.Info^.Params[Index].Size;
  if Result >= 0 then Kind := s^.Info^.Params[Index].Kind;
end;

function RunThread(Data: Pointer): PtrInt;
var
  s: PStart;
  v: TVisit;
  i, Kind: Int64;
  Func: TThunk;
begin
  s := Data;
  EnterProgram(s^.Owner, v);
  InterlockedDecrement(s^.Owner.ThreadsInside); // who started it has counted it
  Func := nil;
  if s^.Info <> nil then Func := s^.Info^.Call;
  if s^.Owner.CallScript(Func, s^.Args, s^.Count, s^.Args + s^.Count) <> 0 then xr_unhandled();
  for i := 0 to s^.Count + s^.RefCount - 1 do
  begin
    ParamSize(s, i, Kind);
    case Kind of
      KIND_STRING, KIND_USTRING: xr_decref_str(PPointer(s^.Args[i])^);
      KIND_ARRAY:                xr_decref_arr(PPointer(s^.Args[i])^);
      KIND_CLASS:                xr_decref_obj(PPointer(s^.Args[i])^);
    end;
  end;
  LeaveProgram(v);
  FreeMem(s^.Values);
  FreeMem(s^.Args);
  Dispose(s);
  Result := 0;
end;

// The values are copied, with a reference of their own: who starts it may go on
function xr_spawn(Func: Pointer; Count: Int64; Args: PPointer; RefCount: Int64; Refs: PPointer): Int64; cdecl;
const
  STACK_IS_RESERVED = $10000; // the size is of the reserve
var
  s: PStart;
  i, n, Kind, Size: Int64;
  From: Pointer;
  ID: TThreadID;
begin
  New(s);
  s^.Owner    := CurrentThread()^.Owner;
  s^.Info     := s^.Owner.EntryOf(Func);
  s^.Count    := Count;
  s^.RefCount := RefCount;
  s^.Args     := GetMem((Count + RefCount) * SizeOf(Pointer));
  Size := 0;
  for i := 0 to Count + RefCount - 1 do
  begin
    n := ParamSize(s, i, Kind);
    if n > 0 then Size += (n + 15) and not 15;
  end;
  s^.Values := GetMem(Size);
  Multi := True;
  Size  := 0;
  for i := 0 to Count + RefCount - 1 do
  begin
    if i < Count then From := Args[i] else From := Refs[i - Count];
    n := ParamSize(s, i, Kind);
    if n >= 0 then
    begin
      Move(From^, s^.Values[Size], n);
      From := s^.Values + Size;
      Size += (n + 15) and not 15;
      if Kind = KIND_CLASS then xr_incref_obj(PPointer(From)^)
      else if Kind <> 0    then KeepValue(PPointer(From)^);
    end;
    s^.Args[i] := From;
  end;
  EnterCriticalSection(s^.Owner.Lock);
  Inc(s^.Owner.ThreadsInside);
  LeaveCriticalSection(s^.Owner.Lock);
  ThreadsByUs := ThreadsByUs or not IsMultiThread;
  Result := Int64(BeginThread(nil, 16 shl 20, @RunThread, s, STACK_IS_RESERVED, ID));
end;

// ---- C calls the program ----------------------------------------------------

function DoNothing(p: Pointer): PtrInt;
begin
  Result := 0;
end;

// C code can call us from threads of its own. Free Pascal gives threads their own
// variables only once it has started one itself
procedure ExpectThreads();
begin
  if IsMultiThread then Exit;
  ThreadsByUs := True;
  CloseThread(BeginThread(@DoNothing));
end;

function TProgram.MakeCallback(Stub, Func: Pointer; Count: Int64; Refs: PPointer; IsShared: Boolean): Pointer;
const
  BLOCK = 65536;
var
  c: PCallback;
  i: Int32;
  p: PByte;
begin
  if Func = nil then Exit(nil);
  ExpectThreads();
  EnterCriticalSection(Lock);
  c := nil;
  if IsShared then
  begin
    c := Shared;
    while (c <> nil) and (c^.Func <> Func) do c := c^.Next;
  end;
  if c = nil then
  begin
    if Unused = nil then
    begin
      SetLength(Blocks, Length(Blocks) + 1);
      Blocks[High(Blocks)] := VirtualAlloc(nil, BLOCK, MEM_COMMIT or MEM_RESERVE, PAGE_EXECUTE_READWRITE);
      for i := 0 to BLOCK div SizeOf(TCallback) - 1 do
      begin
        c := PCallback(Blocks[High(Blocks)]) + i;
        c^.Next := Unused;
        Unused  := c;
      end;
    end;
    c := Unused;
    Unused   := c^.Next;
    c^.Owner := Self;
    c^.Func  := Func;
    c^.Call  := ThunkOf(Func);
    c^.Count := Count;
    c^.Refs  := nil;
    c^.Next  := nil;
    c^.State := cbOwned;
    if Count > 0 then
    begin
      c^.Refs := GetMem(Count * SizeOf(Pointer));
      Move(Refs^, c^.Refs^, Count * SizeOf(Pointer));
    end;
    // mov r10, c; mov r11, Stub; jmp r11 (LLVM takes a `nest` argument in r10)
    p := @c^.Code[0];
    PUInt16(p)^       := $BA49;
    PPointer(p + 2)^  := c;
    PUInt16(p + 10)^  := $BB49;
    PPointer(p + 12)^ := Stub;
    PUInt32(p + 20)^  := $00E3FF41;
    if IsShared then
    begin
      c^.State := cbShared;
      c^.Next  := Shared;
      Shared   := c;
    end;
  end;
  LeaveCriticalSection(Lock);
  Result := @c^.Code[0];
end;

function xr_callback(Stub, Func: Pointer; Count: Int64; Refs: PPointer): Pointer; cdecl;
begin
  Result := CurrentThread()^.Owner.MakeCallback(Stub, Func, Count, Refs, False);
end;

// The same pointer each time
function xr_shared_callback(Stub, Func: Pointer): Pointer; cdecl;
begin
  Result := CurrentThread()^.Owner.MakeCallback(Stub, Func, 0, nil, True);
end;

procedure FreeCallback(Code: PByte);
var
  c: PCallback;
  Owner: TProgram;
begin
  if Code = nil then Exit;
  c     := PCallback(Code - PtrUInt(@PCallback(nil)^.Code));
  Owner := c^.Owner;
  EnterCriticalSection(Owner.Lock);
  if c^.State = cbOwned then // a shared one stays
  begin
    FreeMem(c^.Refs);
    c^.State := cbUnused;
    c^.Next  := Owner.Unused;
    Owner.Unused := c;
  end;
  LeaveCriticalSection(Owner.Lock);
end;

procedure CallbackFailed(Thread: PThread);
begin
  if (Thread^.Halting <> 0) or (Thread^.Current = nil) then Exit;
  if Thread^.Depth < 2 then // there is no caller to raise it in
  begin
    xr_unhandled();
    Exit;
  end;
  if Thread^.CallbackError <> nil then Exit; // the first one is kept
  Thread^.CallbackError := Thread^.Current;
  Thread^.Current := nil;
  InterlockedIncrement(Thread^.Owner.Table^.CallbackErrors^);
end;

// From the code that C has the address of, with where it put the arguments
procedure xr_run_callback(c: PCallback; Args: Pointer; Count: Int64); cdecl;
var v: TVisit;
begin
  EnterProgram(c^.Owner, v);
  if c^.Owner.CallScript(c^.Call, Args, Count, c^.Refs) <> 0 then CallbackFailed(v.Thread);
  LeaveProgram(v);
end;

function xr_after_native(Location: TLocation): Int32; cdecl;
var
  Thread: PThread;
  Obj: Pointer;
begin
  Thread := CurrentThread();
  Obj    := Thread^.CallbackError;
  if Obj = nil then Exit(0);
  Thread^.CallbackError := nil;
  InterlockedDecrement(Thread^.Owner.Table^.CallbackErrors^);
  SetException(Thread, Obj);
  if Location <> 0 then AddTrace(Thread, Location);
  Result := 1;
end;

// Finds a C function, the first time that the program calls it
function xr_import(var Func: Pointer; Index: Int64; Location: TLocation): Int32; cdecl;
var
  Handle: TLibHandle;
  Lib, Sym, Text: string;
begin
  Lib    := CurrentThread()^.Owner.Code.Imports[Index].Lib;
  Sym    := CurrentThread()^.Owner.Code.Imports[Index].Sym;
  Handle := NilHandle;
  if Lib <> '' then Handle := System.LoadLibrary(UTF8Decode(Lib));
  if Handle <> NilHandle then
  begin
    Func := Windows.GetProcAddress(Handle, PChar(Sym));
    if Func <> nil then Exit(0);
    Text := 'Cannot find `' + Sym + '` in the library `' + Lib + '`';
  end else
    Text := 'Cannot load the library `' + Lib + '`, for `' + Sym + '`';
  RaiseText(Ord(nekGeneric), TextOf(Text), Location);
  Result := 1;
end;

// ---- arithmetic -------------------------------------------------------------

function xr_pow(Base, Exponent: Double): Double; cdecl;
begin
  Result := Power(Base, Exponent);
end;

function xr_ipow(Base, Exponent: Int64): Int64; cdecl;
begin
  if Exponent < 0 then Exit(0);
  Result := 1;
  while Exponent <> 0 do
  begin
    if Odd(Exponent) then Result := Result * Base;
    Exponent := Exponent shr 1;
    Base     := Base * Base;
  end;
end;

// ---- the host ---------------------------------------------------------------

function xr_poll(): Int32; cdecl;
var
  Thread: PThread;
  Asked: PInt32;
begin
  Thread := CurrentThread();
  Asked  := Thread^.Owner.Table^.Ask;
  while (Asked^ and (Ord(prPause) or Ord(prStop)) = Ord(prPause)) and (Thread^.NoPause = 0) and (Thread^.StopMe = 0) do
    Sleep(1);
  if (Asked^ and Ord(prStop) <> 0) or (Thread^.StopMe <> 0) then Thread^.Halting := 2;
  Result := Thread^.Halting;
end;

// Runs a native: one of ours, or the host's
function xr_native(Func: TExternalFunc; Params: PParamArray; Res: Pointer): Int32; cdecl;
var
  Thread: PThread;
  Pending: Pointer;
begin
  Result  := 0;
  Thread  := CurrentThread();
  Pending := Thread^.CallbackError; // of an earlier callback: that is for the C code around this one
  try
    Func(Params, Res);
  except
    on E: EProgramHalt do
    begin
      Thread^.Halting := 1;
      Result := 1;
    end;
    on E: Exception do
    begin
      if E is EStackOverflow then
      begin
        Thread^.Deep := 1;
        StackGuard(Thread);
      end;
      RaiseText(Ord(KindOf(E)), TextOf(E.Message), 0);
      Result := 1;
    end;
  end;
  if (Thread^.CallbackError <> Pending) and (xr_after_native(0) <> 0) then Result := 1;
  // it took a while, or was what stops the program
  if (Thread^.Owner.Table^.Ask^ <> 0) and (Thread^.Halting = 0) and (xr_poll() <> 0) then Result := 1;
end;

// The host calls a method of the program. No error goes through the host's code: it
// is told, and the program ends with it
procedure xr_event(Owner: TProgram; Method: PScriptMethod; Args: Pointer; Count: Int64); cdecl;
begin
  if not Owner.Invoke(Method^.Func, Args, Count, Method^.Refs, nil, nil) then Owner.Ask(prStop, True);
end;

// ---- a program --------------------------------------------------------------

constructor TProgram.Create(ATable: PProgramTable; const ACode: TProgramCode);
var i: Int32;
begin
  inherited Create();
  Table     := ATable;
  Code      := ACode;
  Code.Text := nil; // LLVM has made it into machine code
  Classes   := PClassInfo(Code.Classes);
  for i := 0 to High(Code.Classes) do Classes[i].FreeBody := Table^.FreeBodies[i];
  Table^.State^ := Self;
  InitCriticalSection(Lock);
  InitCriticalSection(OutLock);
  ListedLimit := MIN_LIMIT;
  OutBuffer   := GetMem(OUT_SIZE);
  OutFile     := GetStdHandle(STD_OUTPUT_HANDLE);
  OutDirect   := GetFileType(OutFile) = FILE_TYPE_CHAR;
  if OutDirect then SetConsoleOutputCP(CP_UTF8);
  Table^.Init();
end;

destructor TProgram.Destroy;
var
  i: Int32;
  v: TVisit;
begin
  if Table = nil then Exit; // it could not be compiled
  EnterProgram(Self, v);
  for i := 0 to High(Templates) do ReleaseException(Templates[i]);
  LeaveProgram(v);
  for i := 0 to High(Blocks) do VirtualFree(Blocks[i], 0, MEM_RELEASE);
  FreeMem(Listed);
  FreeMem(OutBuffer);
  DoneCriticalSection(Lock);
  DoneCriticalSection(OutLock);
  inherited;
end;

function TProgram.Run(): Int32;
var v: TVisit;
begin
  ExitCode  := 0;
  Unhandled := False;
  EnterProgram(Self, v);
  if CallScript(Table^.Main, nil, 0, nil) <> 0 then xr_unhandled();
  while Collect() > 0 do; // again after a find: it may have held more
  LeaveProgram(v);
  Flush();
  Result := ExitCode;
end;

function TProgram.Invoke(Func: Pointer; Args: Pointer; Count: Int64; Refs: Pointer; Own: PPointer; AOnError: TRuntimeErrorEvent): Boolean;
var
  v: TVisit;
  Outer: TRuntimeErrorEvent;
  NoPause: Int32;
begin
  EnterProgram(Self, v);
  NoPause := v.Thread^.NoPause;
  Outer   := v.Thread^.OnError;
  if Assigned(AOnError) then v.Thread^.OnError := AOnError;
  v.Thread^.Halting := 0;
  v.Thread^.NoPause := 1;
  if Own <> nil then Own^ := v.Thread;
  Result := CallScript(ThunkOf(Func), Args, Count, Refs) = 0;
  if not Result then xr_unhandled();
  if Own <> nil then Own^ := nil;
  v.Thread^.NoPause := NoPause;
  v.Thread^.OnError := Outer;
  v.Thread^.StopMe  := 0;
  LeaveProgram(v);
  if OutCount > 0 then
  begin
    EnterCriticalSection(OutLock);
    Flush();
    LeaveCriticalSection(OutLock);
  end;
end;

function TProgram.Call(Func: Pointer; const Args, Refs: array of Pointer; Own: PPointer; AOnError: TRuntimeErrorEvent): Boolean;
begin
  Result := Invoke(Func, @Args[0], Length(Args), @Refs[0], Own, AOnError);
end;

procedure TProgram.StopCall(Own: PPointer);
var Thread: PThread;
begin
  Thread := Own^;
  if Thread = nil then Exit;
  Thread^.StopMe := 1;
  Ask(prThread, True);
end;

procedure TProgram.Ask(What: EProgramRequest; Wanted: Boolean);
var Old, Changed: Int32;
begin
  repeat
    Old := Table^.Ask^;
    if Wanted then Changed := Old or Ord(What) else Changed := Old and not Ord(What);
  until InterlockedCompareExchange(Table^.Ask^, Changed, Old) = Old;
end;

function TProgram.IsAsked(What: EProgramRequest): Boolean;
begin
  Result := Table^.Ask^ and Ord(What) <> 0;
end;

function TProgram.Globals(): PByte;
begin
  Result := Table^.Globals;
end;

function TProgram.EventCode(Index: Int32): Pointer;
begin
  Result := Table^.Events[Index];
end;

function TProgram.NewObject(ClassID, Size: Int64): Pointer;
begin
  Result := xr_new(ClassID, Size);
  if Classes[ClassID].HasCycles then ListObject(Result);
end;

// All that a program may need of the runtime: this is the one list of it
procedure Add(const Declaration: string; Address: Pointer);
begin
  SetLength(RuntimeLinks, Length(RuntimeLinks) + 1);
  RuntimeLinks[High(RuntimeLinks)].Declaration := Declaration;
  RuntimeLinks[High(RuntimeLinks)].Address     := Address;
end;

initialization
  repeat
    Slot := TlsAlloc();
  until Slot <> 0;
  if Slot >= 64 then raise Exception.Create('Express: this process has no thread slots left');
  SlotOffset := $1480 + 8 * PtrUInt(Slot);

  Add('i32 @xr_is_stopped()',                                          @xr_is_stopped);
  Add('i32 @xr_is_halting()',                                          @xr_is_halting);
  Add('void @xr_event(ptr, ptr, ptr, i64)',                            @xr_event);
  Add('i32 @xr_poll()',                                                @xr_poll);
  Add('i32 @xr_native(ptr, ptr, ptr captures(none))',                  @xr_native);
  Add('void @xr_str_set(ptr captures(none), ptr)',                     @xr_str_set);
  Add('void @xr_str_char(ptr captures(none), i8)',                     @xr_str_char);
  Add('void @xr_str_uchar(ptr captures(none), i16)',                   @xr_str_uchar);
  Add('void @xr_str_cat(ptr captures(none), ptr, ptr)',                @xr_str_cat);
  Add('void @xr_ustr_set(ptr captures(none), ptr)',                    @xr_ustr_set);
  Add('void @xr_ustr_char(ptr captures(none), i16)',                   @xr_ustr_char);
  Add('void @xr_ustr_cat(ptr captures(none), ptr, ptr)',               @xr_ustr_cat);
  Add('void @xr_str_unique(ptr captures(none))',                       @xr_str_unique);
  Add('void @xr_incref(ptr captures(none))',                           @KeepValue);
  Add('void @xr_incref_obj(ptr captures(none))',                       @xr_incref_obj);
  Add('void @xr_decref_str(ptr captures(none))',                       @xr_decref_str);
  Add('void @xr_decref_arr(ptr captures(none))',                       @xr_decref_arr);
  Add('void @xr_decref_obj(ptr captures(none))',                       @xr_decref_obj);
  Add('ptr @xr_new(i64, i64)',                                         @xr_new);
  Add('ptr @xr_new_listed(i64, i64)',                                  @xr_new_listed);
  Add('void @xr_release(ptr captures(none))',                          @xr_release);
  Add('i32 @xr_cast(ptr captures(none), ptr, i32, i64)',               @xr_cast);
  Add('i8 @xr_is(ptr, i32)',                                           @xr_is);
  Add('void @xr_raise(ptr, i64)',                                      @xr_raise);
  Add('void @xr_fault(i64)',                                           @xr_fault);
  Add('i32 @xr_is_fault(ptr)',                                         @xr_is_fault);
  Add('void @xr_caught()',                                             @xr_caught);
  Add('void @xr_abstract()',                                           @xr_abstract);
  Add('void @xr_raise_div(i64)',                                       @xr_raise_div);
  Add('void @xr_raise_range(ptr captures(none), i64, i32, ptr, i64)',  @xr_raise_range);
  Add('void @xr_at(i64)',                                              @xr_at);
  Add('void @xr_get_exception(ptr captures(none))',                    @xr_get_exception);
  Add('void @xr_unset_exception()',                                    @xr_unset_exception);
  Add('void @xr_set_template(i32, ptr)',                               @xr_set_template);
  Add('void @xr_print(ptr)',                                           @xr_print);
  Add('i64 @xr_ipow(i64, i64)',                                        @xr_ipow);
  Add('double @xr_pow(double, double)',                                @xr_pow);
  Add('i32 @xr_import(ptr, i64, i64)',                                 @xr_import);
  Add('i32 @xr_after_native(i64)',                                     @xr_after_native);
  Add('ptr @xr_callback(ptr, ptr, i64, ptr)',                          @xr_callback);
  Add('ptr @xr_shared_callback(ptr, ptr)',                             @xr_shared_callback);
  Add('void @xr_run_callback(ptr, ptr, i64)',                          @xr_run_callback);
  Add('i64 @xr_spawn(ptr, i64, ptr, i64, ptr)',                        @xr_spawn);
  Add('void @xr_unhandled()',                                          @xr_unhandled);

  // what LLVM has
  Add('void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)',                nil);
  Add('void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)',               nil);
  Add('void @llvm.memset.p0.i64(ptr, i8, i64, i1)',                    nil);
  Add('void @llvm.seh.try.begin()',                                    nil);
  Add('void @llvm.seh.try.end()',                                      nil);
  Add('i32 @__CxxFrameHandler3(...)',                                  nil);
  Add('i32 @__C_specific_handler(...)',                                nil);

finalization
  TlsFree(Slot);
end.
