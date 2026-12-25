unit xpr.Machine;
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
  From LLVM IR to machine code: in memory, to run it here (TNativeProgram), or
  as an executable (BuildExecutable).

  This is all that uses LLVM itself: its C API (LLVM-C.dll) and its linker
  (lld-link.exe). Both are looked for when they are needed first, in $XPR_LLVM,
  in `llvm` next to this program, on the PATH and in LLVM_HOME, in that order.

  The runtime (runtime/runtime.c) goes into every program. LLVM's clang makes
  runtime/bin/runtime.bc of it, again whenever the source is newer; so clang is
  not needed to compile programs. The import libraries of Windows are made there
  too, from runtime/*.def: neither Visual Studio nor the Windows SDK is needed.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.Errors;

const
  LLVM_HOME = 'C:\LLVM-23.1.7\bin';

type
  EMachineError = class(Exception);

  // What the program is asked for by another thread. It looks in every loop, if it
  // was compiled so (TEmitOptions.Interruptible)
  EProgramRequest = (prPause = 1, prStop = 2);

  TPlace = record
    Start: PByte;
    Size: PtrUInt;
  end;
  TPlaces = array of TPlace;

  // A program that was compiled to memory. It is there until it is freed.
  //
  // One that is Hosted works together with this program: it calls its routines and
  // uses its variables, and it can be called itself. Both have the same memory
  // manager, so text and arrays can be given from one to the other.
  TNativeProgram = class(TObject)
  private
    FEngine: Pointer;
    FArguments: array of string;
    FHosted, FPrepared: Boolean;
    FUnhandled: Boolean;
    FOnOutput: TOutputEvent;
    FOnError: TRuntimeErrorEvent;
    FAsked: PInt32;
    FCall: function(Func: Pointer; Args: Pointer; Count: Int64; Refs, Own: Pointer): Int32; cdecl;
    // where its code and data are
    FSpace, FNext, FBase: PByte;   // all, what is not used, where the current object file starts
    FSections: TPlaces;            // that are run, of the current one
    FTable: TPlace;                // of its functions, for Windows
    FTables: TPlaces;              // those it has
    procedure Check(Error: Pointer);
    function TakeMemory(Size: PtrUInt; const Name: string; IsCode: Boolean): Pointer;
    function FinishMemory(): Boolean;
    procedure FreeMemory();
  public
    // Module: LLVM IR, in pieces (ProgramToLLVM). Level: 0..3, as clang's -O
    constructor Create(const Module: TStringArray; Level: Int32 = 2; Hosted: Boolean = False);
    destructor Destroy; override;
    // Of a function or a variable that the module keeps, see KEPT. nil: there is none
    function Address(const Name: string): Pointer;
    // Runs the program, once. Its exit code
    function Run(): Int32;
    procedure AddArgument(const Text: string);
    // A bad pointer in the program ends this process, with a report
    procedure CatchCrashes();

    // ---- hosted ----
    // Before anything else, unless it is Run. The events have to be set by now
    procedure Prepare();
    // Runs a routine of the program (what a variable of a method type holds). Args
    // are the addresses of the arguments, that of the result in front. Refs: of the
    // variables it was made with. False when it raised, which was told, or was
    // stopped. Own: where StopCall finds it
    function Call(Func: Pointer; const Args, Refs: array of Pointer; Own: Pointer = nil): Boolean; overload;
    // The same, and its error goes to OnCallError
    function Call(Func: Pointer; const Args, Refs: array of Pointer; Own: Pointer; OnCallError: TRuntimeErrorEvent): Boolean; overload;
    procedure StopCall(Own: Pointer);
    procedure Ask(What: EProgramRequest; Wanted: Boolean);
    function  IsAsked(What: EProgramRequest): Boolean;
    // The program's variables start here
    function Globals(): PByte;
    // Code of a TMethod for the event type of that number in TEmitOptions.Events.
    // Its Data: the address of a method's value (TExpressMethod in xpr.express)
    function EventCode(Index: Int32): Pointer;
    function NewObject(ClassID, Size: Int64): Pointer;
    // An error that it did not handle has ended the program, or a call
    property Unhandled: Boolean read FUnhandled write FUnhandled;
    // Without one, output goes to stdout, and so does the report of an error
    property OnOutput: TOutputEvent read FOnOutput write FOnOutput;
    property OnError: TRuntimeErrorEvent read FOnError write FOnError;
  end;

procedure BuildExecutable(const Module: TStringArray; const FileName: string; Level: Int32 = 2);

// The runtime for an executable, made now if it is not up to date
function RuntimeFile(const Name: string): string;

implementation

uses
  dynlibs, xpr.Utils;

const
  // What is asked for here, all else is the program's own and can be inlined away
  KEPT: array[0..2] of string = ('xr_run', 'xr_set_args', 'xr_catch_crashes');
  KEPT_HOSTED: array[0..12] of string = (
    'xr_host', 'xr_memory', 'xr_prepare', 'xr_run_prepared', 'xr_call', 'xr_stop_thread', 'xr_ask',
    'xr_ask_for', 'xr_host_raise', 'xr_host_object', 'xr_close', 'xm_globals', 'xm_events'
  );

  WINDOWS_X64 = 'x86_64-pc-windows-msvc';
  RELOC_PIC   = 2; // LLVMRelocPIC
  MODEL_SMALL = 3; // LLVMCodeModelSmall

  // LLVM would also put statements next to each other in one vector (SLP). It gains
  // nothing in tests/bench and SciMark: most are the same with it, sieve is slower
  PACK_STATEMENTS = 0;

  // Of the code generator. A value that is only used after a fault can be in a stack
  // slot: another may not have it, where LLVM sees no way from there to the handler
  OWN_SLOTS = '-no-stack-slot-sharing';

type
  PPChar = ^PChar;

  // The parts of LLVM's C API that are used, as they are declared in llvm-c/*.h
  TLLVM = record
    Lib: TLibHandle;
    InitTargetInfo, InitTarget, InitTargetMC, InitAsmPrinter, InitAsmParser: procedure(); cdecl;
    ContextCreate: function(): Pointer; cdecl;
    ContextDispose: procedure(Context: Pointer); cdecl;
    BufferOfText: function(Data: PChar; Length: PtrUInt; Name: PChar): Pointer; cdecl;
    BufferOfFile: function(Path: PChar; var Buffer: Pointer; var Message: PChar): Int32; cdecl;
    DisposeBuffer: procedure(Buffer: Pointer); cdecl;
    ParseIR: function(Context, Buffer: Pointer; var Module: Pointer; var Message: PChar): Int32; cdecl;
    ParseBitcode: function(Context, Buffer: Pointer; var Module: Pointer): Int32; cdecl;
    WriteBitcode: function(Module: Pointer; Path: PChar): Int32; cdecl;
    LinkModules: function(Dest, Source: Pointer): Int32; cdecl;
    DisposeModule: procedure(Module: Pointer); cdecl;
    SetTarget: procedure(Module: Pointer; Triple: PChar); cdecl;
    TargetOf: function(Triple: PChar; var Target: Pointer; var Message: PChar): Int32; cdecl;
    HostCPU, HostFeatures: function(): PChar; cdecl;
    CreateMachine: function(Target: Pointer; Triple, CPU, Features: PChar; Level, Reloc, CodeModel: Int32): Pointer; cdecl;
    DisposeMachine: procedure(Machine: Pointer); cdecl;
    DataLayoutOf: function(Machine: Pointer): Pointer; cdecl;
    SetDataLayout: procedure(Module, Layout: Pointer); cdecl;
    DisposeLayout: procedure(Layout: Pointer); cdecl;
    CreatePassOptions: function(): Pointer; cdecl;
    ParseOptions: procedure(Count: Int32; List: PPChar; Overview: PChar); cdecl;
    PackStatements: procedure(Options: Pointer; Wanted: Int32); cdecl;
    DisposePassOptions: procedure(Options: Pointer); cdecl;
    RunPasses: function(Module: Pointer; Passes: PChar; Machine, Options: Pointer): Pointer; cdecl;
    ErrorMessage: function(Error: Pointer): PChar; cdecl;
    DisposeMessage, DisposeErrorMessage: procedure(Message: PChar); cdecl;
    // the JIT
    SharedContext: function(Context: Pointer): Pointer; cdecl;
    DisposeSharedContext: procedure(Shared: Pointer); cdecl;
    SharedModule: function(Module, Shared: Pointer): Pointer; cdecl;
    CreateEngineBuilder: function(): Pointer; cdecl;
    MachineBuilder: function(Machine: Pointer): Pointer; cdecl;
    SetMachineBuilder: procedure(Builder, Machine: Pointer); cdecl;
    SetLayerCreator: procedure(Builder, Creator, Context: Pointer); cdecl;
    CreateLayer: function(Session, Context, Create, Ending, TakeCode, TakeData, Finish, Release: Pointer): Pointer; cdecl;
    ObjectChanger: function(Engine: Pointer): Pointer; cdecl;
    SetChange: procedure(Changer, Change, Context: Pointer); cdecl;
    BufferStart: function(Buffer: Pointer): PByte; cdecl;
    CreateEngine: function(var Engine: Pointer; Builder: Pointer): Pointer; cdecl;
    DisposeEngine: function(Engine: Pointer): Pointer; cdecl;
    MainLibrary: function(Engine: Pointer): Pointer; cdecl;
    LibrarySymbols: function(var Generator: Pointer; FileName: PChar; Prefix: Int8; Filter, Context: Pointer): Pointer; cdecl;
    AddSymbols: procedure(Lib, Generator: Pointer); cdecl;
    AddModule: function(Engine, Lib, Module: Pointer): Pointer; cdecl;
    Lookup: function(Engine: Pointer; var Address: UInt64; Name: PChar): Pointer; cdecl;
  end;

  // Of Windows
  TWindows = record
    Lib: TLibHandle;
    Take: function(Place: Pointer; Size: PtrUInt; Kind, Protection: UInt32): Pointer; cdecl;
    Release: function(Place: Pointer; Size: PtrUInt; Kind: UInt32): Int32; cdecl;
    Protect: function(Place: Pointer; Size: PtrUInt; Protection: UInt32; var Old: UInt32): Int32; cdecl;
    AddTable: function(Table: Pointer; Count: UInt32; Base: PtrUInt): UInt8; cdecl;
    RemoveTable: function(Table: Pointer): UInt8; cdecl;
  end;

var
  LLVM: TLLVM;
  Windows: TWindows;
  LLVMDir: string; // with its \, '' when it is on the PATH

function LLVMPlaces(): TStringArray;
begin
  SetLength(Result, 5);
  Result[0] := GetEnvironmentVariable('XPR_LLVM');
  if Result[0] <> '' then Result[0] := IncludeTrailingPathDelimiter(Result[0]);
  Result[1] := ExtractFilePath(ParamStr(0)) + 'llvm\';
  Result[2] := ExtractFilePath(ParamStr(0)) + 'llvm\bin\';
  Result[3] := '';
  Result[4] := LLVM_HOME + '\';
end;

procedure LoadLLVM();
var
  Places: TStringArray;
  Options: array[0..1] of PChar;
  i: Int32;

  function Find(const Name: string): Pointer;
  begin
    Result := GetProcAddress(LLVM.Lib, Name);
    if Result = nil then
      raise EMachineError.Create('LLVM-C.dll has no `' + Name + '`: this needs LLVM 23');
  end;

begin
  if LLVM.Lib <> NilHandle then Exit;
  Places := LLVMPlaces();
  for i := 0 to High(Places) do
  begin
    if (i <> 3) and not FileExists(Places[i] + 'LLVM-C.dll') then Continue;
    LLVM.Lib := LoadLibrary(Places[i] + 'LLVM-C.dll');
    if LLVM.Lib = NilHandle then Continue;
    LLVMDir := Places[i];
    Break;
  end;
  if LLVM.Lib = NilHandle then
    raise EMachineError.Create('Cannot find LLVM-C.dll. Set XPR_LLVM to the folder of LLVM 23 that has it');

  Pointer(LLVM.InitTargetInfo)       := Find('LLVMInitializeX86TargetInfo');
  Pointer(LLVM.InitTarget)           := Find('LLVMInitializeX86Target');
  Pointer(LLVM.InitTargetMC)         := Find('LLVMInitializeX86TargetMC');
  Pointer(LLVM.InitAsmPrinter)       := Find('LLVMInitializeX86AsmPrinter');
  Pointer(LLVM.InitAsmParser)        := Find('LLVMInitializeX86AsmParser');
  Pointer(LLVM.ContextCreate)        := Find('LLVMContextCreate');
  Pointer(LLVM.ContextDispose)       := Find('LLVMContextDispose');
  Pointer(LLVM.BufferOfText)         := Find('LLVMCreateMemoryBufferWithMemoryRangeCopy');
  Pointer(LLVM.BufferOfFile)         := Find('LLVMCreateMemoryBufferWithContentsOfFile');
  Pointer(LLVM.DisposeBuffer)        := Find('LLVMDisposeMemoryBuffer');
  Pointer(LLVM.ParseIR)              := Find('LLVMParseIRInContext2');
  Pointer(LLVM.ParseBitcode)         := Find('LLVMParseBitcodeInContext2');
  Pointer(LLVM.WriteBitcode)         := Find('LLVMWriteBitcodeToFile');
  Pointer(LLVM.LinkModules)          := Find('LLVMLinkModules2');
  Pointer(LLVM.DisposeModule)        := Find('LLVMDisposeModule');
  Pointer(LLVM.SetTarget)            := Find('LLVMSetTarget');
  Pointer(LLVM.TargetOf)             := Find('LLVMGetTargetFromTriple');
  Pointer(LLVM.HostCPU)              := Find('LLVMGetHostCPUName');
  Pointer(LLVM.HostFeatures)         := Find('LLVMGetHostCPUFeatures');
  Pointer(LLVM.CreateMachine)        := Find('LLVMCreateTargetMachine');
  Pointer(LLVM.DisposeMachine)       := Find('LLVMDisposeTargetMachine');
  Pointer(LLVM.DataLayoutOf)         := Find('LLVMCreateTargetDataLayout');
  Pointer(LLVM.SetDataLayout)        := Find('LLVMSetModuleDataLayout');
  Pointer(LLVM.DisposeLayout)        := Find('LLVMDisposeTargetData');
  Pointer(LLVM.CreatePassOptions)    := Find('LLVMCreatePassBuilderOptions');
  Pointer(LLVM.ParseOptions)         := Find('LLVMParseCommandLineOptions');
  Pointer(LLVM.PackStatements)       := Find('LLVMPassBuilderOptionsSetSLPVectorization');
  Pointer(LLVM.DisposePassOptions)   := Find('LLVMDisposePassBuilderOptions');
  Pointer(LLVM.RunPasses)            := Find('LLVMRunPasses');
  Pointer(LLVM.ErrorMessage)         := Find('LLVMGetErrorMessage');
  Pointer(LLVM.DisposeMessage)       := Find('LLVMDisposeMessage');
  Pointer(LLVM.DisposeErrorMessage)  := Find('LLVMDisposeErrorMessage');
  Pointer(LLVM.SharedContext)        := Find('LLVMOrcCreateNewThreadSafeContextFromLLVMContext');
  Pointer(LLVM.DisposeSharedContext) := Find('LLVMOrcDisposeThreadSafeContext');
  Pointer(LLVM.SharedModule)         := Find('LLVMOrcCreateNewThreadSafeModule');
  Pointer(LLVM.CreateEngineBuilder)  := Find('LLVMOrcCreateLLJITBuilder');
  Pointer(LLVM.MachineBuilder)       := Find('LLVMOrcJITTargetMachineBuilderCreateFromTargetMachine');
  Pointer(LLVM.SetMachineBuilder)    := Find('LLVMOrcLLJITBuilderSetJITTargetMachineBuilder');
  Pointer(LLVM.SetLayerCreator)      := Find('LLVMOrcLLJITBuilderSetObjectLinkingLayerCreator');
  Pointer(LLVM.CreateLayer)          := Find('LLVMOrcCreateRTDyldObjectLinkingLayerWithMCJITMemoryManagerLikeCallbacks');
  Pointer(LLVM.ObjectChanger)        := Find('LLVMOrcLLJITGetObjTransformLayer');
  Pointer(LLVM.SetChange)            := Find('LLVMOrcObjectTransformLayerSetTransform');
  Pointer(LLVM.BufferStart)          := Find('LLVMGetBufferStart');
  Pointer(LLVM.CreateEngine)         := Find('LLVMOrcCreateLLJIT');
  Pointer(LLVM.DisposeEngine)        := Find('LLVMOrcDisposeLLJIT');
  Pointer(LLVM.MainLibrary)          := Find('LLVMOrcLLJITGetMainJITDylib');
  Pointer(LLVM.LibrarySymbols)       := Find('LLVMOrcCreateDynamicLibrarySearchGeneratorForPath');
  Pointer(LLVM.AddSymbols)           := Find('LLVMOrcJITDylibAddGenerator');
  Pointer(LLVM.AddModule)            := Find('LLVMOrcLLJITAddLLVMIRModule');
  Pointer(LLVM.Lookup)               := Find('LLVMOrcLLJITLookup');

  LLVM.InitTargetInfo();
  LLVM.InitTarget();
  LLVM.InitTargetMC();
  LLVM.InitAsmPrinter();
  LLVM.InitAsmParser();
  Options[0] := PChar('xprc');
  Options[1] := PChar(OWN_SLOTS);
  LLVM.ParseOptions(2, @Options[0], nil);

  Windows.Lib := LoadLibrary('kernel32.dll');
  Pointer(Windows.Take)        := GetProcAddress(Windows.Lib, 'VirtualAlloc');
  Pointer(Windows.Release)     := GetProcAddress(Windows.Lib, 'VirtualFree');
  Pointer(Windows.Protect)     := GetProcAddress(Windows.Lib, 'VirtualProtect');
  Pointer(Windows.AddTable)    := GetProcAddress(Windows.Lib, 'RtlAddFunctionTable');
  Pointer(Windows.RemoveTable) := GetProcAddress(Windows.Lib, 'RtlDeleteFunctionTable');
end;

// A program that comes with LLVM
function Tool(const Name: string): string;
var
  Places: TStringArray;
  i: Int32;
begin
  Places := LLVMPlaces();
  for i := 0 to High(Places) do
    if (i <> 3) and FileExists(Places[i] + Name) then Exit(Places[i] + Name);
  Result := Name;
end;

procedure RunTool(const Name, Arguments: string);
var Code: Int64;
begin
  Code := ExecuteProcess(Tool(Name), Arguments);
  if Code <> 0 then
    raise EMachineError.Create(Name + ' failed, with exit code ' + IntToStr(Code) + ': ' + Arguments);
end;

function Quoted(const Path: string): string;
begin
  Result := '"' + Path + '"';
end;

// ---- the runtime ------------------------------------------------------------

function RuntimeDir(): string;
var
  Places: array[0..3] of string;
  i: Int32;
begin
  Places[0] := GetEnvironmentVariable('XPR_HOME');
  if Places[0] <> '' then Places[0] := IncludeTrailingPathDelimiter(Places[0]) + 'runtime';
  Places[1] := ExtractFilePath(ParamStr(0)) + 'runtime';
  Places[2] := ExtractFilePath(ParamStr(0)) + '..\runtime';
  Places[3] := 'runtime';
  for i := 0 to High(Places) do
    if (Places[i] <> '') and (FileExists(Places[i] + '\runtime.c') or FileExists(Places[i] + '\bin\runtime.bc')) then
      Exit(Places[i] + '\');
  raise EMachineError.Create('Cannot find the folder `runtime` of Express. Set XPR_HOME to where Express is');
end;

function RuntimeFile(const Name: string): string;
var Source, Dir, Fresh: string;
begin
  Dir    := RuntimeDir();
  Result := Dir + 'bin\' + Name;
  if Name = 'runtime.bc' then Source := Dir + 'runtime.c'
  else                        Source := Dir + ChangeFileExt(Name, '.def');
  if FileExists(Result) and (not FileExists(Source) or (FileAge(Result) >= FileAge(Source))) then Exit;

  CreateDir(Dir + 'bin');
  // under a name of its own first: another process may be doing the same
  Fresh := Result + '.' + IntToStr(GetProcessID());
  if Name = 'runtime.bc' then
    // no builtins are switched off, so that memcpy and the like are inlined. Unwind
    // tables: Windows needs them to find who handles a fault
    RunTool('clang.exe', '--target=' + WINDOWS_X64 + ' -O2 -nostdlibinc -Xclang -funwind-tables=2' +
            ' -fno-delete-null-pointer-checks' +
            ' -Wno-incompatible-library-redeclaration -c -emit-llvm ' + Quoted(Source) + ' -o ' + Quoted(Fresh))
  else
    RunTool('llvm-dlltool.exe', '-m i386:x86-64 -d ' + Quoted(Source) + ' -l ' + Quoted(Fresh));
  if FileExists(Result) then DeleteFile(Result);
  if not RenameFile(Fresh, Result) then DeleteFile(Fresh);
end;

// ---- modules ----------------------------------------------------------------

function TextAt(P: PChar; Length: Int64): string;
begin
  Result := '';
  if Length <= 0 then Exit;
  SetLength(Result, Length);
  Move(P^, Result[1], Length);
end;

// Up to the 0. For Express itself, string(P) says that there is one of its texts at P
function TextOf(P: PChar): string;
var n: Int64;
begin
  n := 0;
  if P <> nil then
    while (P + n)^ <> #0 do Inc(n);
  Result := TextAt(P, n);
end;

procedure Refuse(const What: string; Message: PChar);
var Text: string;
begin
  Text := What;
  if Message <> nil then
  begin
    Text := Text + ': ' + TextOf(Message);
    LLVM.DisposeMessage(Message);
  end;
  raise EMachineError.Create(Text);
end;

procedure CheckError(Error: Pointer);
var
  Message: PChar;
  Text: string;
begin
  if Error = nil then Exit;
  Message := LLVM.ErrorMessage(Error); // it frees the error
  Text    := TextOf(Message);
  LLVM.DisposeErrorMessage(Message);
  raise EMachineError.Create('LLVM: ' + Text);
end;

function ReadModule(Context: Pointer; const Text: string): Pointer;
var
  Buffer: Pointer;
  Message: PChar;
  Name: string;
  Bad: Boolean;
begin
  Name    := 'program';
  Result  := nil;
  Message := nil;
  Buffer  := LLVM.BufferOfText(PChar(Text), Length(Text), PChar(Name));
  Bad     := LLVM.ParseIR(Context, Buffer, Result, Message) <> 0;
  LLVM.DisposeBuffer(Buffer);
  if Bad then Refuse('LLVM does not take the IR of this program', Message);
end;

function ReadBitcode(Context: Pointer; const FileName: string): Pointer;
var
  Buffer: Pointer;
  Message: PChar;
  Bad: Boolean;
begin
  Result  := nil;
  Message := nil;
  Buffer  := nil;
  if LLVM.BufferOfFile(PChar(FileName), Buffer, Message) <> 0 then
    Refuse('Cannot read ' + FileName, Message);
  Bad := LLVM.ParseBitcode(Context, Buffer, Result) <> 0;
  LLVM.DisposeBuffer(Buffer);
  if Bad then Refuse('Cannot read the bitcode in ' + FileName, nil);
end;

function JoinedText(const Pieces: TStringArray): string;
var
  i: Int32;
  Total, n: SizeInt;
begin
  Total := 0;
  for i := 0 to High(Pieces) do Inc(Total, Length(Pieces[i]));
  SetLength(Result, Total);
  n := 1;
  for i := 0 to High(Pieces) do
    if Pieces[i] <> '' then
    begin
      Move(Pieces[i][1], Result[n], Length(Pieces[i]));
      Inc(n, Length(Pieces[i]));
    end;
end;

// ---- in memory --------------------------------------------------------------

procedure TNativeProgram.Check(Error: Pointer);
begin
  CheckError(Error);
end;

// ---- what a hosted program calls here. Nothing may raise through its code ----

type
  // As runtime.c has them
  THostTable = record
    Data, Call, Output, Error: Pointer;
  end;
  PHostTable = ^THostTable;
  TMemoryTable = record
    Get, Zero, Resize, Free: Pointer;
  end;
  PMemoryTable = ^TMemoryTable;

// Floating point as the program expects it: no division raises
{$IFDEF EXPRESS}
function  MaskFloats(): UInt32; begin Result := 0; end;
procedure RestoreFloats(Old: UInt32); begin end;
{$ELSE}
function MaskFloats(): UInt32;
begin
  Result := GetMXCSR();
  SetMXCSR($1F80);
end;

procedure RestoreFloats(Old: UInt32);
begin
  SetMXCSR(Old);
end;
{$ENDIF}

function HostCall(Data, Func: Pointer; Params: PParamArray; Res: Pointer): Int32; cdecl;
var
  Give: procedure(Text: PChar; Length: Int64); cdecl;
  ErrorText: string;
begin
  Result := 0;
  try
    TExternalFunc(Func)(Params, Res);
  except
    on E: Exception do
    begin
      ErrorText := E.Message;
      Pointer(Give) := TNativeProgram(Data).Address('xr_host_raise');
      Give(PChar(ErrorText), Length(ErrorText));
      Result := 1;
    end;
  end;
end;

procedure HostOutput(Data: Pointer; Text: PChar; Length: Int64; NewLine: Int32); cdecl;
var Event: TOutputEvent;
begin
  Event := TNativeProgram(Data).OnOutput;
  try
    Event(TextAt(Text, Length), NewLine <> 0);
  except
  end;
end;

threadvar
  CallError: TRuntimeErrorEvent; // of the call that this thread makes

function HostError(Data: Pointer; ClassName_, Text: PChar; Length: Int64; FileName: PChar; Line, Column: Int64; Trace: PChar): Int32; cdecl;
var
  Where: TDocPos;
  Event: TRuntimeErrorEvent;
begin
  Result := 0;
  TNativeProgram(Data).Unhandled := True;
  Event := CallError;
  if not Assigned(Event) then Event := TNativeProgram(Data).OnError;
  if not Assigned(Event) then Exit;
  Result := 1;
  try
    Where          := NoDocPos;
    Where.Document := TextOf(FileName);
    Where.Line     := Line;
    Where.Column   := Column - 1; // it is kept from 0
    Event(TextAt(Text, Length), Where, TextOf(Trace));
  except
  end;
end;

{$IFNDEF EXPRESS} // the runtime of a compiled Express has the same memory already
function HostGet(Size: PtrUInt): Pointer; cdecl;
begin
  if Size = 0 then Size := 1;
  Result := GetMem(Size);
end;

function HostZero(Size: PtrUInt): Pointer; cdecl;
begin
  if Size = 0 then Size := 1;
  Result := AllocMem(Size);
end;

function HostResize(P: Pointer; Size: PtrUInt): Pointer; cdecl;
begin
  Result := ReallocMem(P, Size);
end;

procedure HostFree(P: Pointer); cdecl;
begin
  FreeMem(P);
end;

function DoNothing(P: Pointer): PtrInt;
begin
  Result := 0;
end;

// A thread that the program starts, or a C library, can call this program. FPC
// gives threads their own variables only once it has started one itself
procedure ExpectThreads();
begin
  if IsMultiThread then Exit;
  WaitForThreadTerminate(BeginThread(@DoNothing), 0);
end;
{$ENDIF}

// ---- the memory of a program ----

// LLVM asks here for the memory of each section of an object file. All of them have to
// be near each other, and Windows is told where the functions are: without that it
// finds no handler for a fault.

const
  SPACE = Int64($7FFF0000); // reserved, code reaches no further than 2 GB. It takes no memory

  PAGE_WRITE   = 4;
  PAGE_RUN     = $20;
  MEM_COMMIT   = $1000;
  MEM_RESERVE  = $2000;
  MEM_RELEASE  = $8000;

function TNativeProgram.TakeMemory(Size: PtrUInt; const Name: string; IsCode: Boolean): Pointer;
var Place: TPlace;
begin
  if FSpace = nil then
  begin
    FSpace := Windows.Take(nil, SPACE, MEM_RESERVE, PAGE_WRITE);
    FNext  := FSpace;
  end;
  if (FSpace = nil) or (Int64(Size) > SPACE - (FNext - FSpace) - 4096) then Exit(nil);
  if FBase = nil then FBase := FNext;
  Place.Start := FNext;
  Place.Size  := Size;
  FNext  := FNext + ((Int64(Size) + 4096) and not Int64(4095));
  Result := Windows.Take(Place.Start, Size + 1, MEM_COMMIT, PAGE_WRITE);
  if Name = '.pdata' then FTable := Place;
  // .xdata has a jump to the routine that reads it
  if IsCode or (Name = '.xdata') then
  begin
    SetLength(FSections, Length(FSections) + 1);
    FSections[High(FSections)] := Place;
  end;
end;

// The object file is in its place
function TNativeProgram.FinishMemory(): Boolean;
var
  i: Int32;
  Old: UInt32;
  Count: Int64;
  Entry: PUInt32;
begin
  Result := True;
  for i := 0 to High(FSections) do
    if Windows.Protect(FSections[i].Start, FSections[i].Size + 1, PAGE_RUN, Old) = 0 then Result := False;
  // [start, end, unwind information] of each function, as distances. What is behind
  // the last one is not theirs
  Count := 0;
  Entry := PUInt32(FTable.Start);
  if Entry <> nil then
    while (Int64(FTable.Size) >= (Count + 1) * 12) and ((Entry + 1)^ > Entry^) do
    begin
      Inc(Count);
      Entry := Entry + 3;
    end;
  if Count > 0 then
  begin
    if Windows.AddTable(FTable.Start, Count, PtrUInt(FBase)) = 0 then Result := False;
    SetLength(FTables, Length(FTables) + 1);
    FTables[High(FTables)] := FTable;
  end;
  FTable.Start := nil;
  FBase        := nil;
  SetLength(FSections, 0);
end;

procedure TNativeProgram.FreeMemory();
var i: Int32;
begin
  for i := 0 to High(FTables) do Windows.RemoveTable(FTables[i].Start);
  SetLength(FTables, 0);
  if FSpace <> nil then Windows.Release(FSpace, 0, MEM_RELEASE);
  FSpace := nil;
end;

function TakeCode(Data: Pointer; Size: PtrUInt; Alignment, ID: UInt32; Name: PChar): Pointer; cdecl;
begin
  Result := TNativeProgram(Data).TakeMemory(Size, TextOf(Name), True);
end;

function TakeData(Data: Pointer; Size: PtrUInt; Alignment, ID: UInt32; Name: PChar; ReadOnly: Int32): Pointer; cdecl;
begin
  Result := TNativeProgram(Data).TakeMemory(Size, TextOf(Name), False);
end;

function FinishCode(Data: Pointer; Message: Pointer): Int32; cdecl;
begin
  Result := Ord(not TNativeProgram(Data).FinishMemory());
end;

function SameMemory(Data: Pointer): Pointer; cdecl;
begin
  Result := Data;
end;

procedure KeepMemory(Data: Pointer); cdecl;
begin
end;

function CreateLayer(Data, Session: Pointer; Triple: PChar): Pointer; cdecl;
begin
  Result := LLVM.CreateLayer(Session, Data, @SameMemory, @KeepMemory, @TakeCode, @TakeData, @FinishCode, @KeepMemory);
end;

// The constants that code reads from memory have names that all object files share,
// such as `__real@3ff0000000000000`. The layer above takes that for something that it
// has to find elsewhere. There is only one object file: they are made its own.
function OwnConstants(Data: Pointer; Buffer: PPointer): Pointer; cdecl;
const
  SYMBOL   = 18; // bytes of one: name 8, value 4, section 2, type 2, class 1, how many more belong to it 1
  EXTERN   = 2;
  PRIVATE_ = 3;
var
  Start, At, Name: PByte;
  Count, i: Int64;
begin
  Result := nil;
  Start  := LLVM.BufferStart(Buffer^);
  At     := Start + PUInt32(Start + 8)^;
  Count  := PUInt32(Start + 12)^;
  i      := 0;
  while i < Count do
  begin
    Name := At;
    if PUInt32(At)^ = 0 then Name := Start + PUInt32(Start + 8)^ + Count * SYMBOL + PUInt32(At + 4)^;
    // __xmm@, __ymm@, __zmm@, __real@
    if ((At + 16)^ = EXTERN) and (Name^ = Ord('_')) and ((Name + 1)^ = Ord('_')) and
       (((Name + 5)^ = Ord('@')) or ((Name + 6)^ = Ord('@'))) then (At + 16)^ := PRIVATE_;
    i  := i + 1 + (At + 17)^;
    At := At + SYMBOL * (1 + (At + 17)^);
  end;
end;

constructor TNativeProgram.Create(const Module: TStringArray; Level: Int32; Hosted: Boolean);
var
  Context, Code, Runtime, Target, Machine, Layout, Options, Builder, Lib, Symbols, Shared: Pointer;
  Message, CPU, Features: PChar;
  Triple, Passes, Name: string;
  i: Int32;
begin
  inherited Create();
  LoadLLVM();
  FHosted := Hosted;
  Context := LLVM.ContextCreate();
  Code    := ReadModule(Context, JoinedText(Module));
  Runtime := ReadBitcode(Context, RuntimeFile('runtime.bc'));
  Triple  := WINDOWS_X64;
  LLVM.SetTarget(Code, PChar(Triple));

  Target  := nil;
  Message := nil;
  if LLVM.TargetOf(PChar(Triple), Target, Message) <> 0 then Refuse('LLVM', Message);
  CPU      := LLVM.HostCPU();
  Features := LLVM.HostFeatures();
  Machine  := LLVM.CreateMachine(Target, PChar(Triple), CPU, Features, Level, RELOC_PIC, MODEL_SMALL);
  LLVM.DisposeMessage(CPU);
  LLVM.DisposeMessage(Features);

  Layout := LLVM.DataLayoutOf(Machine);
  LLVM.SetDataLayout(Code, Layout);
  LLVM.DisposeLayout(Layout);
  if LLVM.LinkModules(Code, Runtime) <> 0 then Refuse('LLVM cannot link the runtime', nil);

  Passes := 'internalize<';
  for i := 0 to High(KEPT) do
  begin
    if i > 0 then Passes := Passes + ';';
    Passes := Passes + 'preserve-gv=' + KEPT[i];
  end;
  for i := 0 to High(KEPT_HOSTED) do
    if Hosted then Passes := Passes + ';preserve-gv=' + KEPT_HOSTED[i];
  Passes  := Passes + '>,globaldce,default<O' + IntToStr(Level) + '>';
  Options := LLVM.CreatePassOptions();
  LLVM.PackStatements(Options, PACK_STATEMENTS);
  Check(LLVM.RunPasses(Code, PChar(Passes), Machine, Options));
  LLVM.DisposePassOptions(Options);

  Builder := LLVM.CreateEngineBuilder();
  LLVM.SetMachineBuilder(Builder, LLVM.MachineBuilder(Machine)); // the machine is its, now
  LLVM.SetLayerCreator(Builder, @CreateLayer, Pointer(Self));
  Check(LLVM.CreateEngine(FEngine, Builder));
  LLVM.SetChange(LLVM.ObjectChanger(FEngine), @OwnConstants, nil);
  Lib := LLVM.MainLibrary(FEngine);
  for i := 0 to 2 do
  begin
    if i = 0 then Name := 'kernel32.dll' else if i = 1 then Name := 'ucrtbase.dll' else Name := 'ntdll.dll';
    Symbols := nil;
    Check(LLVM.LibrarySymbols(Symbols, PChar(Name), 0, nil, nil));
    LLVM.AddSymbols(Lib, Symbols);
  end;
  Shared := LLVM.SharedContext(Context);
  Check(LLVM.AddModule(FEngine, Lib, LLVM.SharedModule(Code, Shared)));
  LLVM.DisposeSharedContext(Shared); // the module has it
end;

destructor TNativeProgram.Destroy;
var Close: procedure(); cdecl;
begin
  if FPrepared then
  begin
    Pointer(Close) := Address('xr_close');
    Close();
  end;
  if FEngine <> nil then Check(LLVM.DisposeEngine(FEngine));
  FreeMemory();
  inherited;
end;

function TNativeProgram.Address(const Name: string): Pointer;
var Found: UInt64;
begin
  Found := 0;
  Check(LLVM.Lookup(FEngine, Found, PChar(Name)));
  Result := Pointer(PtrUInt(Found));
end;

procedure TNativeProgram.AddArgument(const Text: string);
begin
  SetLength(FArguments, Length(FArguments) + 1);
  FArguments[High(FArguments)] := Text;
end;

procedure TNativeProgram.CatchCrashes();
var Install: procedure(); cdecl;
begin
  Pointer(Install) := Address('xr_catch_crashes');
  Install();
end;

function TNativeProgram.Run(): Int32;
var
  Start: function(): Int32; cdecl;
  SetArguments: procedure(Count: Int64; List: Pointer); cdecl;
  List: array of PChar;
  i: Int32;
  Floats: UInt32;
begin
  if FHosted then
  begin
    Prepare();
    Pointer(Start) := Address('xr_run_prepared');
    FUnhandled := False;
  end else
    Pointer(Start) := Address('xr_run');
  if Length(FArguments) > 0 then
  begin
    Pointer(SetArguments) := Address('xr_set_args');
    SetLength(List, Length(FArguments));
    for i := 0 to High(List) do List[i] := PChar(FArguments[i]);
    SetArguments(Length(List), @List[0]);
  end;
  Floats := MaskFloats();
  Result := Start();
  RestoreFloats(Floats);
end;

procedure TNativeProgram.Prepare();
var
  Start: procedure(); cdecl;
  Host: PHostTable;
  {$IFNDEF EXPRESS}
  Memory: PMemoryTable;
  {$ENDIF}
begin
  if FPrepared then Exit;
  FPrepared := True;
  {$IFNDEF EXPRESS}
  ExpectThreads();
  Memory := Address('xr_memory');
  Memory^.Get    := @HostGet;
  Memory^.Zero   := @HostZero;
  Memory^.Resize := @HostResize;
  Memory^.Free   := @HostFree;
  {$ENDIF}
  Host := Address('xr_host');
  Host^.Data  := Pointer(Self);
  Host^.Call  := Pointer(@HostCall);
  Host^.Error := Pointer(@HostError);
  if Assigned(FOnOutput) then Host^.Output := Pointer(@HostOutput);
  FAsked := Address('xr_ask');
  Pointer(FCall) := Address('xr_call');
  Pointer(Start) := Address('xr_prepare');
  Start();
end;

function TNativeProgram.Call(Func: Pointer; const Args, Refs: array of Pointer; Own: Pointer): Boolean;
var
  Floats: UInt32;
  A, R: Pointer;
begin
  Prepare();
  A := nil;
  R := nil;
  if Length(Args) > 0 then A := @Args[0];
  if Length(Refs) > 0 then R := @Refs[0];
  Floats := MaskFloats();
  Result := FCall(Func, A, Length(Args), R, Own) = 0;
  RestoreFloats(Floats);
end;

function TNativeProgram.Call(Func: Pointer; const Args, Refs: array of Pointer; Own: Pointer; OnCallError: TRuntimeErrorEvent): Boolean;
var Outer: TRuntimeErrorEvent;
begin
  Outer     := CallError;
  CallError := OnCallError;
  Result    := Call(Func, Args, Refs, Own);
  CallError := Outer;
end;

procedure TNativeProgram.StopCall(Own: Pointer);
var Stop: procedure(Own: Pointer); cdecl;
begin
  Pointer(Stop) := Address('xr_stop_thread');
  Stop(Own);
end;

procedure TNativeProgram.Ask(What: EProgramRequest; Wanted: Boolean);
var AskFor: procedure(What, Wanted: Int32); cdecl;
begin
  Pointer(AskFor) := Address('xr_ask_for');
  AskFor(Ord(What), Ord(Wanted));
end;

function TNativeProgram.IsAsked(What: EProgramRequest): Boolean;
begin
  Result := (FAsked <> nil) and (FAsked^ and Ord(What) <> 0);
end;

function TNativeProgram.Globals(): PByte;
begin
  Result := PPointer(Address('xm_globals'))^;
end;

function TNativeProgram.EventCode(Index: Int32): Pointer;
begin
  Result := PPointer(Address('xm_events') + Index * SizeOf(Pointer))^;
end;

function TNativeProgram.NewObject(ClassID, Size: Int64): Pointer;
var Make: function(ClassID, Size: Int64): Pointer; cdecl;
begin
  Prepare();
  Pointer(Make) := Address('xr_host_object');
  Result := Make(ClassID, Size);
end;

// ---- an executable ----------------------------------------------------------

procedure BuildExecutable(const Module: TStringArray; const FileName: string; Level: Int32);
var
  Context, Code: Pointer;
  Bitcode, Builtins, Arguments: string;
begin
  LoadLLVM();
  Context := LLVM.ContextCreate();
  Code    := ReadModule(Context, JoinedText(Module));
  Bitcode := ChangeFileExt(FileName, '.bc');
  if LLVM.WriteBitcode(Code, PChar(Bitcode)) <> 0 then
    raise EMachineError.Create('Cannot write ' + Bitcode);
  LLVM.DisposeModule(Code);
  LLVM.ContextDispose(Context);

  // the linker optimizes and compiles: the whole program with its runtime, in
  // parts at the same time. safeicf: functions with the same code are not made one if
  // something has their address, which says which function it is
  Arguments := '/nologo /Brepro /nodefaultlib /entry:xr_start /subsystem:console /stack:67108864' +
               ' /opt:safeicf /opt:lldlto=' + IntToStr(Level) + ' /opt:lldltopartitions=16 /mllvm:-vectorize-slp=false /mllvm:' + OWN_SLOTS +
               ' /out:' + Quoted(FileName) + ' ' + Quoted(Bitcode) + ' ' + Quoted(RuntimeFile('runtime.bc')) +
               ' ' + Quoted(RuntimeFile('kernel32.lib')) + ' ' + Quoted(RuntimeFile('ucrtbase.lib')) +
               ' ' + Quoted(RuntimeFile('ntdll.lib'));
  if GetEnvironmentVariable('XPR_MAP') <> '' then
    Arguments := Arguments + ' /map:' + Quoted(ChangeFileExt(FileName, '.map'));
  try
    RunTool('lld-link.exe', Arguments);
  finally
    DeleteFile(Bitcode);
  end;
end;

end.
